#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Persistent GHC-JVM compiler daemon (``ghcd``) with bounded K-worker scheduler.

``ghcd`` listens on a user-owned Unix domain socket and executes compilation
requests on behalf of thin ``ghc`` client wrappers. It owns a single
system-wide worker budget (``threading.Semaphore(max_jobs)``) so that
``cabal build -jM --ghc-options=-jN`` fan-out becomes queued work items on one
bounded scheduler instead of N x M competing compiler threads.

Wire protocol: one newline-delimited JSON request per ``AF_UNIX`` stream
connection, one newline-delimited JSON response, then close::

    request  {"op": "compile", "cwd": "/abs/path", "argv": [...],
              "env": {...}, "umask": 18, "stdin_b64": "..."}
             {"op": "status"} | {"op": "shutdown"}
    response {"status": "ok", "returncode": 0,
              "stdout_b64": "...", "stderr_b64": "..."}
             {"status": "ok", <status fields...>}
             {"status": "error", "message": "..."}

Single-flag metadata queries (``--version``, ``--numeric-version``, ``--info``,
``--supported-extensions``, ``--supported-languages``, ``--print-libdir``) are
served through the compiler itself (never fabricated) and cached per compiler
fingerprint; cold queries also respect the ``max_jobs`` bound.
"""

from __future__ import annotations

import argparse
import base64
import errno
import hashlib
import json
import os
import re
import select
import signal
import socket
import stat
import struct
import subprocess
import sys
import threading
import time
from pathlib import Path

try:
    import fcntl
except ImportError:  # pragma: no cover - POSIX-only fast path
    fcntl = None  # type: ignore[assignment]

REPO_ROOT = Path(__file__).resolve().parents[1]

DEFAULT_COMPILER = str(
    REPO_ROOT / ".build" / "native-cli" / "bin" / "jvm-unknown-java25-ghc"
)

#: Exact single-flag argv shapes served by the metadata query fast-path.
QUERY_FLAGS = (
    "--version",
    "--numeric-version",
    "--info",
    "--supported-extensions",
    "--supported-languages",
    "--print-libdir",
)

# Note [B3 query-flag set]:
# ``QUERY_FLAGS`` stays a tuple (public contract: stable order for help
# text and any external introspection), while ``is_metadata_query``
# probes the frozenset copy so the per-request probe is O(1) instead of
# an O(len(QUERY_FLAGS)) tuple scan on every compile request.
_QUERY_FLAGS_SET = frozenset(QUERY_FLAGS)

_ATTACHED_JOBS_RE = re.compile(r"^-j(\d+)$")


def _compiler_fingerprint(path: str) -> tuple[int, int] | None:
    """``(st_mtime_ns, st_size)`` for ``path``, or ``None`` on ``OSError``."""
    try:
        st = os.stat(path)
    except OSError:
        return None
    return (st.st_mtime_ns, st.st_size)


#: Bound for a Unix socket path in bytes (macOS ``sun_path`` is 104 bytes
#: including the NUL terminator -- the most restrictive common limit, so a
#: pinned path works everywhere). Overlong paths fail ``bind``/``connect``
#: with ``[Errno 22] Invalid argument`` instead of a diagnosable error, so
#: every entry point validates first (see :func:`validate_socket_path`).
MAX_SOCKET_PATH_BYTES = 104

#: Bounded blocking time for daemon-side socket sends (status/compile
#: responses). Reads are already bounded by :func:`_read_request` (30 s);
#: an unbounded send lets one stalled client wedge its handler thread
#: forever, so :func:`_handle_connection` applies this bound too.
SEND_TIMEOUT_SECONDS = 30.0

#: Bounded wait when :func:`serve` stops a stale epoch-mismatched daemon
#: before taking over its socket (INV-COMP-008). Expiry fails closed.
STALE_TAKEOVER_TIMEOUT_S = 10.0


def _sha_file(path: str) -> str | None:
    """SHA-256 hex digest of ``path``, or ``None`` when unreadable.

    The INV-COMP-008 daemon epoch: :func:`serve` binds the socket to this
    digest and restarts (never reuses) a live daemon whose epoch differs,
    so a rebuilt compiler/RTS can never serve stale bytecode.
    """
    try:
        digest = hashlib.sha256()
        with open(path, "rb") as stream:
            for block in iter(lambda: stream.read(1048576), b""):
                digest.update(block)
    except OSError:
        return None
    return digest.hexdigest()


def validate_socket_path(path: str) -> str | None:
    """Fail-closed validation of a daemon socket path.

    Returns an error string when the path is unusable (relative,
    embedded NUL/newline, or over the AF_UNIX length bound), else None.
    Mirrors ``ghc_daemon_lifecycle.validate_socket_path`` without
    importing it (ghcd stays dependency-free for installs).
    """
    if not path or not os.path.isabs(path):
        return "daemon socket must be an absolute path, got %r" % (path,)
    if any(c in path for c in ("\0", "\r", "\n")):
        return "daemon socket carries NUL/newline; refusing %r" % (path,)
    if len(path.encode("utf-8")) > MAX_SOCKET_PATH_BYTES:
        return ("daemon socket exceeds %d bytes: %r "
                "(AF_UNIX sun_path is bounded; use a shorter TMPDIR)" %
                (MAX_SOCKET_PATH_BYTES, path))
    return None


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
    """User-scoped per-toolchain default socket path.

    ``${XDG_RUNTIME_DIR:-/tmp}/ghc-jvm-${UID}/ghcd-${tag}.sock``, overridden by
    ``GHC_JVM_DAEMON_SOCKET``. The ``tag`` binds the path to one compiler
    binary (abspath, mtime, size) so different ``GHC_JVM_REAL_COMPILER``
    values never collide on the same daemon.
    """
    override = os.environ.get("GHC_JVM_DAEMON_SOCKET")
    if override:
        return override
    run_dir = os.environ.get("XDG_RUNTIME_DIR", "/tmp") or "/tmp"
    try:
        uid = os.getuid()
    except AttributeError:  # pragma: no cover - non-POSIX fallback
        uid = 0
    comp = compiler if compiler is not None else default_compiler()
    return os.path.join(run_dir, f"ghc-jvm-{uid}", f"ghcd-{_socket_tag(comp)}.sock")


def default_max_jobs() -> int:
    """Default worker capacity: ``min(cpu_count, 4)``, floor 1.

    Honors ``GHC_JVM_DAEMON_JOBS``, falling back to the ``GHCD_CORES`` alias.
    """
    fallback = min(os.cpu_count() or 4, 4)
    raw = os.environ.get("GHC_JVM_DAEMON_JOBS")
    if raw is None or raw == "":
        raw = os.environ.get("GHCD_CORES")
    if raw is None or raw == "":
        return fallback
    try:
        return max(1, int(raw))
    except ValueError:
        return fallback


def default_idle_timeout() -> float:
    """Default idle auto-shutdown delay in seconds (15 minutes)."""
    try:
        return float(os.environ.get("GHC_JVM_DAEMON_IDLE_TIMEOUT", "900"))
    except ValueError:
        return 900.0


def default_compiler() -> str:
    """Underlying compiler executable for compilation requests."""
    return os.environ.get("GHC_JVM_REAL_COMPILER", DEFAULT_COMPILER)


# Note [B3 scheduler argv scan]:
# ``normalize_argv_for_scheduler`` is one left-to-right pass over
# ``argv`` (no rescan, no quadratic ``argv[:i]``/``argv[i + 1:]``
# slicing). The attached-``-j`` regex is precompiled at module level
# and attempted only when the arg starts with ``-j`` (the pattern is
# anchored ``^-j`` so anything else cannot match); every other shape
# is a constant-time prefix/equality test. Output order and the
# last-wins ``requested`` value are unchanged.
def normalize_argv_for_scheduler(
    argv: list[str],
) -> tuple[list[str], int | None]:
    """Strip nested per-process ``-j`` parallelism flags.

    When ``cabal build -jM --ghc-options=-jN`` forwards ``-j`` / ``-j<N>`` /
    ``-jsem`` / ``--jobs=<N>`` inside ``argv``, each scheduled compilation
    already holds exactly one slot of the daemon-wide ``K``-slot budget, so
    the nested per-process flags are removed instead of spawning ``N`` threads
    per job.

    GHC only accepts bare ``-j`` or attached ``-j<N>`` -- never ``-j <N>``
    with a space -- so a bare ``-j`` is stripped without consuming the next
    positional argument (which may be a module/target named e.g. ``2``).
    Likewise a bare ``--jobs`` is stripped without consuming a following
    argument.

    Returns ``(normalized_argv, requested_jobs)`` where ``requested_jobs`` is
    the last nested parallelism count seen, or ``None`` when ``argv`` carried
    no counted ``-j`` flag. All other flags are preserved byte-for-byte and
    in order.
    """
    out: list[str] = []
    requested: int | None = None
    i = 0
    n = len(argv)
    while i < n:
        arg = argv[i]
        if arg == "-j":
            # Never consume the next argument: GHC has no "-j <N>" spelling.
            i += 1
            continue
        # See Note [B3 scheduler argv scan]: the pattern is anchored
        # ``^-j``, so non-``-j`` args skip the regex engine entirely.
        attached = _ATTACHED_JOBS_RE.match(arg) if arg.startswith("-j") else None
        if attached:
            requested = int(attached.group(1))
            i += 1
            continue
        if arg == "-jsem":
            # Drop the semaphore-name argument that follows "-jsem".
            i += 2 if i + 1 < n else 1
            continue
        if arg.startswith("-jsem="):
            i += 1
            continue
        if arg.startswith("--jobs="):
            value = arg[len("--jobs="):]
            if value.isdigit():
                requested = int(value)
            i += 1
            continue
        if arg == "--jobs":
            # Never consume a following argument.
            i += 1
            continue
        out.append(arg)
        i += 1
    return out, requested


def is_metadata_query(argv: list[str]) -> bool:
    """True for exact single-flag metadata queries served via the fast-path."""
    # See Note [B3 query-flag set].
    return len(argv) == 1 and argv[0] in _QUERY_FLAGS_SET


def _b64encode(data: bytes) -> str:
    return base64.b64encode(data).decode("ascii")


def _b64decode(text: str) -> bytes:
    return base64.b64decode(text.encode("ascii")) if text else b""


def _send_json(conn: socket.socket, obj: dict) -> None:
    """Send one canonical newline-delimited JSON response.

    Keys sort canonically so warm-daemon responses are byte-identical no
    matter which construction order (``umask`` present or not, ``status``
    versus ``compile`` shape) produced the mapping: cold ``-j1``,
    warm ``-j1``, and warm concurrent ``-j8`` clients observe the
    identical wire bytes for identical results.
    """
    conn.sendall((json.dumps(obj, sort_keys=True) + "\n").encode("utf-8"))


# Note [B3 socket line buffering]:
# Socket readers accumulate ``recv`` chunks in a list and join once.
# Repeated ``buf += chunk`` on immutable ``bytes`` copies the whole
# prefix per chunk (O(N^2) on large compile requests). The delimiter
# is the single byte ``b"\n"``, which can never straddle two chunks,
# so testing each chunk preserves the exact loop-exit behavior while
# the running total preserves the exact size-limit check.
def _recv_line(conn: socket.socket, *, limit: int | None = None, what: str = "request") -> bytes:
    """One newline-delimited frame (bytes before ``b"\n"``).

    Raises ``ValueError("<what> exceeds size limit")`` exactly when the
    old accumulate-then-check loop raised; callers map empty frames to
    their own errors as before.
    """
    parts: list[bytes] = []
    total = 0
    while True:
        chunk = conn.recv(65536)
        if not chunk:
            break
        parts.append(chunk)
        total += len(chunk)
        if limit is not None and total > limit:
            raise ValueError(f"{what} exceeds size limit")
        if b"\n" in chunk:
            break
    line, _, _ = b"".join(parts).partition(b"\n")
    return line


def _read_request(conn: socket.socket, *, limit: int = 64 * 1024 * 1024) -> dict:
    conn.settimeout(30.0)
    line = _recv_line(conn, limit=limit, what="request")
    if not line.strip():
        raise ValueError("empty request")
    return json.loads(line.decode("utf-8"))


def _verify_peer_uid(conn: socket.socket, socket_path: str) -> bool:
    """True when the socket file and (where available) the peer are ours.

    Refuses sockets that are not user-owned ``AF_UNIX`` sockets and sockets
    carrying any group/other permission bit.
    """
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
            # Best-effort macOS LOCAL_PEERCRED (level 0, type 0x001) check:
            # struct xucred starts with (version, uid) as native uint32s.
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


def _client_disconnected(conn: socket.socket | None) -> bool:
    """True when the client on ``conn`` has gone away.

    A readable socket whose peek returns ``b""`` (or raises a non-transient
    socket error) means the peer closed the connection.
    """
    if conn is None:
        return False
    try:
        readable, _, _ = select.select([conn], [], [], 0.0)
    except (OSError, ValueError):
        return True
    if not readable:
        return False
    try:
        peek = conn.recv(1, socket.MSG_PEEK | socket.MSG_DONTWAIT)
    except BlockingIOError:
        return False
    except (ConnectionError, OSError):
        return True
    return peek == b""


def _kill_process_group(proc: subprocess.Popen) -> None:
    """SIGTERM then (after 0.2s) SIGKILL the compiler process group."""
    try:
        os.killpg(proc.pid, signal.SIGTERM)
    except (OSError, ProcessLookupError):
        return
    try:
        proc.wait(timeout=0.2)
    except subprocess.TimeoutExpired:
        try:
            os.killpg(proc.pid, signal.SIGKILL)
        except (OSError, ProcessLookupError):
            pass


def _status_response(sock_path: str, *, timeout: float = 2.0) -> dict | None:
    """The live daemon's status mapping, or None when unreachable/invalid.

    An overlong/unusable socket path is never dialed (it could only
    fail ``connect`` with ``[Errno 22]``); a stalled acceptor that never
    answers expires on the bound instead of wedging the caller.
    """
    if validate_socket_path(sock_path) is not None:
        return None
    try:
        conn = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    except OSError:
        return None
    try:
        conn.settimeout(timeout)
        conn.connect(sock_path)
        _send_json(conn, {"op": "status"})
        # See Note [B3 socket line buffering].
        line = _recv_line(conn)
        resp = json.loads(line.decode("utf-8"))
    except (OSError, ValueError):
        return None
    finally:
        try:
            conn.close()
        except OSError:
            pass
    return resp if isinstance(resp, dict) else None


def _probe_live(sock_path: str, *, timeout: float = 2.0) -> bool:
    """True when a live daemon answers ``status`` on ``sock_path``."""
    resp = _status_response(sock_path, timeout=timeout)
    return isinstance(resp, dict) and resp.get("status") == "ok"


def _reuse_decision(sock_path: str, compiler: str) -> str:
    """How :func:`serve` must treat a live daemon on ``sock_path``.

    Returns ``"reuse"`` only when both epochs are known and equal (the
    same compiler generation already serves: refuse the collision);
    ``"refuse"`` when our own epoch is unknowable (never disturb a live
    daemon blind); otherwise ``"takeover"`` (epoch mismatch, or a live
    daemon predating the epoch field: bounded stop, then bind fresh).
    INV-COMP-008: a rebuilt compiler/RTS is never served stale bytes.
    """
    resp = _status_response(sock_path)
    live_epoch = resp.get("compiler_sha256") if isinstance(resp, dict) else None
    if not isinstance(live_epoch, str) or not live_epoch:
        live_epoch = None
    our_epoch = _sha_file(compiler)
    if live_epoch is not None and our_epoch is not None and live_epoch == our_epoch:
        return "reuse"
    if our_epoch is None:
        return "refuse"
    return "takeover"


def _socket_parent_ok(parent: str) -> tuple[bool, str]:
    """Refuse socket parents that another local user could tamper with."""
    try:
        st_dir = os.lstat(parent)
    except OSError as exc:
        return False, f"cannot stat socket directory {parent}: {exc}"
    if stat.S_ISLNK(st_dir.st_mode):
        return False, f"ghcd: refusing socket directory symlink: {parent}"
    if not stat.S_ISDIR(st_dir.st_mode):
        return False, f"ghcd: socket parent is not a directory: {parent}"
    try:
        uid = os.getuid()
    except AttributeError:  # pragma: no cover - non-POSIX fallback
        return True, ""
    if st_dir.st_uid != uid:
        return False, f"ghcd: refusing foreign-owned socket directory: {parent}"
    mode = stat.S_IMODE(st_dir.st_mode)
    if mode & 0o022:
        return (
            False,
            f"ghcd: refusing group/world-writable socket directory: {parent}",
        )
    if os.path.basename(os.path.abspath(parent)) == f"ghc-jvm-{uid}":
        if mode != 0o700:
            return (
                False,
                f"ghcd: refusing insecure daemon directory {parent}: "
                f"mode {mode:o}, want 700",
            )
    return True, ""


class DaemonState:
    """Thread-safe scheduler state shared by all connection handlers."""

    def __init__(self, *, max_jobs: int, compiler: str, socket_path: str):
        self.max_jobs = max(1, max_jobs)
        self.compiler = compiler
        self.socket_path = socket_path
        self.semaphore = threading.Semaphore(self.max_jobs)
        # INV-COMP-008 epoch, fingerprinted once: every status answer
        # binds the socket to this digest (None when unreadable; the
        # reuse gate then refuses blind collisions, never blind reuse).
        self.compiler_sha256 = _sha_file(compiler)
        self.lock = threading.Lock()
        self.active_jobs = 0
        self.queued_jobs = 0
        self.completed_jobs = 0
        self.peak_active_jobs = 0
        self.cache_hits = 0
        self.query_cache: dict[
            tuple[str, tuple[int, int] | None, tuple[str, ...]],
            tuple[int, bytes, bytes],
        ] = {}
        self.start_time = time.monotonic()
        self.last_activity = self.start_time
        self.shutdown_event = threading.Event()

    def _touch(self) -> None:
        self.last_activity = time.monotonic()

    def snapshot(self) -> dict:
        with self.lock:
            return {
                "status": "stopping" if self.shutdown_event.is_set() else "ok",
                "pid": os.getpid(),
                "socket": self.socket_path,
                "compiler": self.compiler,
                "compiler_sha256": self.compiler_sha256,
                "max_jobs": self.max_jobs,
                "active_jobs": self.active_jobs,
                "queued_jobs": self.queued_jobs,
                "completed_jobs": self.completed_jobs,
                "peak_active_jobs": self.peak_active_jobs,
                "cache_hits": self.cache_hits,
                "uptime_sec": round(time.monotonic() - self.start_time, 3),
            }

    def run_query(self, argv: list[str], req: dict | None = None) -> dict:
        """Serve a metadata query through the real compiler, with caching.

        The cache is keyed on ``(compiler, fingerprint, argv)`` so a rebuilt
        compiler binary invalidates stale metadata. No result is fabricated:
        a missing/failing compiler surfaces as an error. Cold queries hold a
        scheduler slot, and only ``ok``/exit-``0`` results are cached.
        """
        if req is None:
            req = {"cwd": os.getcwd(), "env": dict(os.environ)}
        fingerprint = _compiler_fingerprint(self.compiler)
        key = (self.compiler, fingerprint, tuple(argv))
        use_cache = fingerprint is not None
        if use_cache:
            with self.lock:
                cached = self.query_cache.get(key)
                if cached is not None:
                    self.cache_hits += 1
                    self._touch()
                    returncode, out_bytes, err_bytes = cached
                    return {
                        "status": "ok",
                        "returncode": returncode,
                        "stdout_b64": _b64encode(out_bytes),
                        "stderr_b64": _b64encode(err_bytes),
                    }
        try:
            self.semaphore.acquire()
        except BaseException:
            raise
        try:
            try:
                res = self._exec_compiler(list(argv), req, timeout=120.0)
            except subprocess.TimeoutExpired:
                return {"status": "error", "message": "compiler query timed out"}
        finally:
            self.semaphore.release()
        if (
            use_cache
            and res.get("status") == "ok"
            and res.get("returncode") == 0
        ):
            try:
                out_bytes = _b64decode(res.get("stdout_b64") or "")
                err_bytes = _b64decode(res.get("stderr_b64") or "")
            except (ValueError, base64.binascii.Error):
                out_bytes, err_bytes = b"", b""
            with self.lock:
                self.query_cache[key] = (
                    int(res.get("returncode", 0)),
                    out_bytes,
                    err_bytes,
                )
                self.completed_jobs += 1
                self._touch()
        else:
            with self.lock:
                self.completed_jobs += 1
                self._touch()
        return res

    def _exec_compiler(
        self,
        argv: list[str],
        req: dict,
        conn: socket.socket | None = None,
        timeout: float | None = None,
    ) -> dict:
        if not isinstance(req, dict):
            return {"status": "error", "message": "invalid argv"}
        if self.shutdown_event.is_set():
            return {"status": "error", "message": "daemon shutting down"}
        cwd = req.get("cwd")
        if not isinstance(cwd, str) or not cwd:
            return {"status": "error", "message": "missing or invalid cwd"}
        if not os.path.isdir(cwd):
            return {
                "status": "error",
                "message": f"working directory does not exist: {cwd}",
            }
        # Environment isolation: the client must supply its environment and the
        # child inherits ONLY that -- anything unset client-side stays unset in
        # the compiler subprocess (never falling back to the daemon's own env).
        extra = req.get("env")
        if not isinstance(extra, dict) or any(
            not isinstance(k, str) or not isinstance(v, str)
            for k, v in extra.items()
        ):
            return {"status": "error", "message": "missing or invalid env"}
        env = dict(extra)
        umask_val = req.get("umask")
        if isinstance(umask_val, bool) or not isinstance(umask_val, int) or not (0 <= umask_val <= 0o777):
            umask_val = -1
        stdin_b64 = req.get("stdin_b64") or ""
        try:
            stdin_data = _b64decode(stdin_b64) if stdin_b64 else None
        except (ValueError, base64.binascii.Error):
            return {"status": "error", "message": "invalid stdin_b64 payload"}
        try:
            proc = subprocess.Popen(
                [self.compiler, *argv],
                cwd=cwd,
                env=env,
                stdin=subprocess.PIPE if stdin_data is not None else subprocess.DEVNULL,
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                start_new_session=True,
                umask=umask_val,
            )
        except FileNotFoundError as exc:
            return {
                "status": "error",
                "message": f"compiler not found: {self.compiler}: {exc}",
            }
        except (OSError, ValueError, TypeError) as exc:
            return {"status": "error", "message": f"compiler exec failed: {exc}"}
        result: dict = {}
        errors: list[BaseException] = []

        def _communicate() -> None:
            try:
                out, err = proc.communicate(input=stdin_data)
            except BaseException as exc:  # noqa: BLE001 - report via response
                errors.append(exc)
            else:
                result["out"] = out
                result["err"] = err
                result["rc"] = proc.returncode

        worker = threading.Thread(target=_communicate, daemon=True)
        worker.start()
        deadline = time.monotonic() + timeout if timeout else None
        try:
            while worker.is_alive():
                worker.join(0.03)
                if not worker.is_alive():
                    break
                if conn is not None and _client_disconnected(conn):
                    _kill_process_group(proc)
                    try:
                        proc.wait(timeout=5)
                    except (OSError, subprocess.SubprocessError):
                        pass
                    worker.join(timeout=5)
                    return {
                        "status": "error",
                        "message": "cancelled: client disconnected",
                    }
                if self.shutdown_event.is_set() and proc.poll() is None:
                    _kill_process_group(proc)
                    try:
                        proc.wait(timeout=5)
                    except (OSError, subprocess.SubprocessError):
                        pass
                    worker.join(timeout=5)
                    return {
                        "status": "error",
                        "message": "cancelled: daemon shutting down",
                    }
                if deadline is not None and time.monotonic() >= deadline:
                    _kill_process_group(proc)
                    try:
                        proc.wait(timeout=5)
                    except (OSError, subprocess.SubprocessError):
                        pass
                    worker.join(timeout=5)
                    raise subprocess.TimeoutExpired([self.compiler, *argv], timeout)
            worker.join(timeout=10)
        except subprocess.TimeoutExpired:
            raise
        if errors:
            return {
                "status": "error",
                "message": f"compiler exec failed: {errors[0]}",
            }
        if "rc" not in result:
            return {"status": "error", "message": "compiler exec failed: no result"}
        return {
            "status": "ok",
            "returncode": result["rc"],
            "stdout_b64": _b64encode(result["out"] or b""),
            "stderr_b64": _b64encode(result["err"] or b""),
        }

    def run_compile(
        self, req: dict, conn: socket.socket | None = None
    ) -> dict:
        """Run one compilation request inside the bounded K-slot budget."""
        if not isinstance(req, dict):
            return {"status": "error", "message": "invalid argv"}
        argv_raw = req.get("argv")
        if not isinstance(argv_raw, list) or any(
            not isinstance(a, str) for a in argv_raw
        ):
            return {"status": "error", "message": "invalid argv"}
        argv = list(argv_raw)
        if is_metadata_query(argv):
            return self.run_query(argv, req)
        normalized, _requested = normalize_argv_for_scheduler(argv)
        with self.lock:
            self.queued_jobs += 1
        try:
            self.semaphore.acquire()
        except BaseException:
            with self.lock:
                self.queued_jobs -= 1
            raise
        with self.lock:
            self.queued_jobs -= 1
            self.active_jobs += 1
            if self.active_jobs > self.peak_active_jobs:
                self.peak_active_jobs = self.active_jobs
        try:
            if conn is not None and _client_disconnected(conn):
                return {"status": "error", "message": "client disconnected"}
            return self._exec_compiler(normalized, req, conn=conn)
        finally:
            self.semaphore.release()
            with self.lock:
                self.active_jobs -= 1
                self.completed_jobs += 1
                self._touch()


def _handle_connection(conn: socket.socket, state: DaemonState) -> None:
    try:
        if not _verify_peer_uid(conn, state.socket_path):
            return
        # Bound every blocking socket op on this connection: reads via
        # _read_request (30 s) and -- new -- every response send, so one
        # stalled client can wedge at most its own handler thread for
        # the bound, never the daemon. Scheduler waits
        # (_client_disconnected) use non-blocking peeks, unaffected.
        try:
            conn.settimeout(SEND_TIMEOUT_SECONDS)
        except (OSError, ValueError):
            pass
        try:
            req = _read_request(conn)
        except (ValueError, json.JSONDecodeError, socket.timeout) as exc:
            _send_json(conn, {"status": "error", "message": f"bad request: {exc}"})
            return
        if not isinstance(req, dict):
            _send_json(
                conn, {"status": "error", "message": "bad request: expected object"}
            )
            return
        op = req.get("op", "compile")
        if op == "status":
            _send_json(conn, state.snapshot())
        elif op == "shutdown":
            _send_json(conn, {"status": "ok", "stopping": True})
            state.shutdown_event.set()
        elif op == "compile":
            _send_json(conn, state.run_compile(req, conn=conn))
        else:
            _send_json(conn, {"status": "error", "message": f"unknown op: {op}"})
    except OSError:
        pass
    finally:
        try:
            conn.close()
        except OSError:
            pass


def _handle_tracked(
    conn: socket.socket,
    state: DaemonState,
    handlers: set[threading.Thread],
    handlers_lock: threading.Lock,
) -> None:
    me = threading.current_thread()
    with handlers_lock:
        handlers.add(me)
    try:
        _handle_connection(conn, state)
    finally:
        with handlers_lock:
            handlers.discard(me)


def _idle_watchdog(state: DaemonState, idle_timeout: float) -> None:
    while not state.shutdown_event.wait(0.05):
        if idle_timeout is None or idle_timeout <= 0:
            continue
        with state.lock:
            idle = state.active_jobs == 0 and state.queued_jobs == 0
            quiet_for = time.monotonic() - state.last_activity
        if idle and quiet_for >= idle_timeout:
            state.shutdown_event.set()
            return


def _settle_live_socket(sock_path: str, compiler: str) -> str | None:
    """Apply the INV-COMP-008 reuse gate to a socket path.

    Returns None when the caller may proceed to bind (no live daemon,
    or a stale one was stopped on the bound); otherwise an error line
    for stderr. The same compiler generation already serving refuses
    the collision; a stale epoch (rebuilt compiler/RTS, or a live
    daemon predating the epoch field) is stopped on a bound and taken
    over, never reused; an unfingerprintable local compiler never
    disturbs a live daemon blind.
    """
    if not os.path.lexists(sock_path) or not _probe_live(sock_path):
        return None
    decision = _reuse_decision(sock_path, compiler)
    if decision == "reuse":
        return f"ghcd: daemon already running on {sock_path}"
    if decision == "refuse":
        return (
            "ghcd: daemon already running on "
            f"{sock_path} and the local compiler "
            "fingerprint is unavailable; refusing to "
            "disturb it"
        )
    print(
        f"ghcd: stale daemon epoch on {sock_path}; "
        "stopping it before binding fresh",
        file=sys.stderr,
    )
    _client_shutdown(sock_path, timeout=STALE_TAKEOVER_TIMEOUT_S)
    deadline = time.monotonic() + STALE_TAKEOVER_TIMEOUT_S
    while time.monotonic() < deadline and _probe_live(sock_path):
        time.sleep(0.05)
    if _probe_live(sock_path):
        return f"ghcd: stale daemon on {sock_path} did not stop"
    return None


def serve(
    *,
    socket_path: str,
    max_jobs: int,
    idle_timeout: float,
    compiler: str,
) -> int:
    """Run the accept loop until ``--shutdown`` or the idle timeout."""
    socket_path = os.path.abspath(socket_path)
    # Fail fast with a diagnosable message: binding an overlong path
    # would otherwise die in ``bind`` with bare ``[Errno 22]``.
    problem = validate_socket_path(socket_path)
    if problem is not None:
        print(f"ghcd: {problem}", file=sys.stderr)
        return 1
    parent = os.path.dirname(socket_path) or "."
    if not os.path.lexists(parent):
        try:
            os.makedirs(parent, mode=0o700, exist_ok=True)
            os.chmod(parent, 0o700)
        except OSError as exc:
            print(
                f"ghcd: cannot create socket directory {parent}: {exc}",
                file=sys.stderr,
            )
            return 1
    ok, reason = _socket_parent_ok(parent)
    if not ok:
        print(reason, file=sys.stderr)
        return 1
    try:
        uid = os.getuid()
    except AttributeError:  # pragma: no cover - non-POSIX fallback
        uid = 0
    # The live-socket gate runs BEFORE the lock below: a takeover
    # candidate must be able to stop the lock-holding stale daemon
    # first (the lock releases when the stale serve loop exits).
    err = _settle_live_socket(socket_path, compiler)
    if err is not None:
        print(err, file=sys.stderr)
        return 1
    # Lifetime daemon lock: exactly one daemon owns this socket path. The
    # lock file is created mode 0600 and held open until serve() exits.
    lock_fd: int | None = None
    if fcntl is not None:
        lock_path = socket_path + ".daemon.lock"
        old_umask = os.umask(0o077)
        try:
            lock_fd = os.open(lock_path, os.O_RDWR | os.O_CREAT, 0o600)
        except OSError as exc:
            print(
                f"ghcd: cannot create daemon lock {lock_path}: {exc}",
                file=sys.stderr,
            )
            return 1
        finally:
            os.umask(old_umask)
        try:
            try:
                os.fchmod(lock_fd, 0o600)
            except OSError:
                pass
            fcntl.flock(lock_fd, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except OSError as exc:
            if isinstance(exc, BlockingIOError) or exc.errno in (
                errno.EAGAIN,
                errno.EACCES,
            ):
                print(
                    f"ghcd: another daemon owns {socket_path}",
                    file=sys.stderr,
                )
            else:
                print(
                    f"ghcd: cannot lock {lock_path}: {exc}",
                    file=sys.stderr,
                )
            try:
                os.close(lock_fd)
            except OSError:
                pass
            return 1
    try:
        # Re-gate under the lock: another daemon may have bound between
        # the pre-lock check and the lock acquisition.
        err = _settle_live_socket(socket_path, compiler)
        if err is not None:
            print(err, file=sys.stderr)
            return 1
        if os.path.lexists(socket_path):
            try:
                st_sock = os.lstat(socket_path)
            except OSError as exc:
                print(
                    f"ghcd: cannot stat {socket_path}: {exc}",
                    file=sys.stderr,
                )
                return 1
            if not stat.S_ISSOCK(st_sock.st_mode) or st_sock.st_uid != uid:
                print(
                    "ghcd: refusing to overwrite non-socket or foreign path: "
                    f"{socket_path}",
                    file=sys.stderr,
                )
                return 1
            try:
                os.unlink(socket_path)
            except OSError as exc:
                print(
                    f"ghcd: cannot remove stale socket {socket_path}: {exc}",
                    file=sys.stderr,
                )
                return 1
        listener = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        # Note [ghcd close-on-exec]:
        # ``socket.socket`` fds are non-inheritable by default (PEP 446)
        # and ``subprocess.Popen`` uses ``close_fds=True``, so exec'd
        # compilers never inherit daemon fds. The explicit calls below
        # pin that contract (and are asserted by the w190-03 triad) so
        # a future default change cannot leak the listener into builds.
        try:
            os.set_inheritable(listener.fileno(), False)
        except (OSError, ValueError):
            pass
        try:
            # Create the socket with no group/other bits from the start, then
            # tighten to 0600 (bind applies the umask to 0777, yielding 0700).
            old_umask = os.umask(0o077)
            try:
                listener.bind(socket_path)
            finally:
                os.umask(old_umask)
        except OSError as exc:
            print(f"ghcd: cannot bind {socket_path}: {exc}", file=sys.stderr)
            return 1
        try:
            os.chmod(socket_path, 0o600)
        except OSError:
            pass
        listener.listen(128)
        listener.settimeout(0.2)

        state = DaemonState(
            max_jobs=max_jobs, compiler=compiler, socket_path=socket_path
        )
        handlers: set[threading.Thread] = set()
        handlers_lock = threading.Lock()

        def _request_stop(signum, _frame) -> None:  # noqa: ARG001
            state.shutdown_event.set()

        for sig in (signal.SIGINT, signal.SIGTERM):
            try:
                signal.signal(sig, _request_stop)
            except (OSError, ValueError):
                pass

        watchdog = threading.Thread(
            target=_idle_watchdog, args=(state, idle_timeout), daemon=True
        )
        watchdog.start()
        try:
            while not state.shutdown_event.is_set():
                try:
                    conn, _ = listener.accept()
                except socket.timeout:
                    continue
                except OSError:
                    break
                # See Note [ghcd close-on-exec].
                try:
                    os.set_inheritable(conn.fileno(), False)
                except (OSError, ValueError):
                    pass
                with state.lock:
                    state._touch()
                worker = threading.Thread(
                    target=_handle_tracked,
                    args=(conn, state, handlers, handlers_lock),
                    daemon=True,
                )
                worker.start()
        finally:
            try:
                listener.close()
            except OSError:
                pass
            # Graceful drain: wait briefly for in-flight handlers so a
            # --shutdown either observes finished work or (via the shutdown
            # event) already-terminated children.
            deadline = time.monotonic() + 5.0
            for thread in list(handlers):
                remaining = deadline - time.monotonic()
                if remaining <= 0:
                    break
                thread.join(timeout=remaining)
            try:
                if os.path.lexists(socket_path) and not _probe_live(socket_path):
                    try:
                        st_sock = os.lstat(socket_path)
                    except OSError:
                        st_sock = None
                    if (
                        st_sock is not None
                        and stat.S_ISSOCK(st_sock.st_mode)
                        and st_sock.st_uid == uid
                    ):
                        os.unlink(socket_path)
            except OSError:
                pass
        return 0
    finally:
        if lock_fd is not None:
            try:
                os.close(lock_fd)
            except OSError:
                pass


def _client_status(socket_path: str) -> int:
    problem = validate_socket_path(socket_path)
    if problem is not None:
        print(f"ghcd: {problem}", file=sys.stderr)
        return 1
    try:
        conn = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        conn.settimeout(5.0)
        conn.connect(socket_path)
    except OSError:
        print(f"ghcd: no daemon running on {socket_path}", file=sys.stderr)
        return 1
    try:
        _send_json(conn, {"op": "status"})
        # See Note [B3 socket line buffering].
        line = _recv_line(conn)
        resp = json.loads(line.decode("utf-8"))
        print(json.dumps(resp, indent=2, sort_keys=True))
        return 0
    except (OSError, ValueError) as exc:
        print(f"ghcd: status failed: {exc}", file=sys.stderr)
        return 1
    finally:
        try:
            conn.close()
        except OSError:
            pass


def _client_shutdown(socket_path: str, *, timeout: float = 10.0) -> int:
    # An unusable path can host no daemon: idempotent success, no noise.
    if validate_socket_path(socket_path) is not None:
        return 0
    try:
        conn = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        conn.settimeout(5.0)
        conn.connect(socket_path)
    except OSError:
        # Nothing to stop; the socket is already closed.
        return 0
    try:
        _send_json(conn, {"op": "shutdown"})
        try:
            conn.recv(65536)
        except OSError:
            pass
    finally:
        try:
            conn.close()
        except OSError:
            pass
    deadline = time.monotonic() + timeout
    while time.monotonic() < deadline:
        if not os.path.exists(socket_path) and not _probe_live(socket_path):
            return 0
        time.sleep(0.02)
    if not _probe_live(socket_path):
        return 0
    print(f"ghcd: daemon on {socket_path} did not stop", file=sys.stderr)
    return 1


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        prog="ghcd",
        description="Persistent GHC-JVM compiler daemon with bounded K-worker scheduler.",
    )
    parser.add_argument("--socket", default=None, help="Unix domain socket path.")
    parser.add_argument(
        "--jobs",
        "-j",
        dest="jobs",
        type=int,
        default=None,
        help="Bounded system-wide compilation worker pool capacity K.",
    )
    parser.add_argument(
        "--idle-timeout",
        type=float,
        default=None,
        help="Idle seconds before automatic graceful shutdown.",
    )
    parser.add_argument(
        "--compiler", default=None, help="Underlying compiler executable."
    )
    parser.add_argument(
        "--status",
        action="store_true",
        help="Print daemon status JSON and exit.",
    )
    parser.add_argument(
        "--shutdown",
        "--stop",
        dest="shutdown",
        action="store_true",
        help="Request graceful daemon shutdown and exit.",
    )
    parser.add_argument(
        "--serve",
        action="store_true",
        help="Run the accept loop (default when no client command is given).",
    )
    return parser


def main(argv: list[str] | None = None) -> int:
    parser = build_parser()
    args = parser.parse_args(argv)
    compiler = args.compiler or default_compiler()
    socket_path = args.socket or default_socket_path(compiler)
    if args.status:
        return _client_status(socket_path)
    if args.shutdown:
        return _client_shutdown(socket_path)
    max_jobs = args.jobs if args.jobs is not None else default_max_jobs()
    idle_timeout = (
        args.idle_timeout if args.idle_timeout is not None else default_idle_timeout()
    )
    return serve(
        socket_path=socket_path,
        max_jobs=max(1, max_jobs),
        idle_timeout=idle_timeout,
        compiler=compiler,
    )


if __name__ == "__main__":
    sys.exit(main())
