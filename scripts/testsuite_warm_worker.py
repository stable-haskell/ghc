#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Persistent resident-JVM compile pool and compile-reuse guard.

``WarmCompilerPool`` keeps one persistent
``ghcjvm.compiler.driver.ResidentSourceWorker`` JVM per worker thread, so
a matrix campaign pays one cold start (plus JIT warm-up) instead of one
JVM per test. Every request carries the exact driver argv the cold
subprocess would have received, and every response carries the exact
``(rc, stdout, stderr)`` the cold run would have produced; the pool adds
no verdict of its own.

Respawn discipline (the worker halts itself after a request timeout, so
a stale compile task can never bleed into a later response):

* a response with ``rc == 124`` means that worker halted: discard it and
  lazily spawn a fresh JVM on the next request from that thread;
* EOF, a response-line timeout, or a malformed response line means the
  worker is suspect: kill it, respawn once, and retry the request on the
  fresh worker (each matrix test compiles in its own scratch directory,
  so a retry cannot collide with a previous attempt);
* a worker that served ``recycle_every`` requests is retired
  proactively (default 500) to bound JIT-profile and heap drift.

``--reuse-compile-from`` discipline (INV-TEST-001..004): a previous
``matrix-run.json`` shard doc may supply verdicts for compile-only
runners, but only when its ``way`` and ``commit`` exactly match this
run; anything else fails closed. Run runners (``*_run``) always execute
live and never consult the reuse map.

Standard library only.
"""
from __future__ import annotations

import json
import os
import select
import socket
import stat
import subprocess
import sys
import threading
import time
from collections import deque
from pathlib import Path

#: Entry point the pool spawns (``java -cp <classpath> <MAIN>``).
RESIDENT_WORKER_MAIN = "ghcjvm.compiler.driver.ResidentSourceWorker"

#: Worker rc when the per-request bound fires (mirrors the Java worker
#: and ``run_bounded``: 124 on timeout, never a hang).
TIMEOUT_RC = 124

#: Extra seconds the pool waits past the request ``timeout_ms`` for the
#: worker's verdict line (the worker answers ``rc 124`` itself at the
#: bound, then halts; the slack only covers scheduling jitter).
RESPONSE_SLACK_S = 30.0

#: Compile-only runners whose stored verdicts may be reused from a
#: matching ``way``/``commit`` shard doc. Run runners (``*_run``,
#: ``compile_and_run``, ``warn_and_run``, ...) are deliberately absent:
#: they always execute live. Names are the catalog ``r`` spellings
#: (underscores); the old dashed ``backpack-compile`` spellings never
#: matched a real runner.
REUSABLE_COMPILE_RUNNERS = frozenset({
    "compile",
    "compile_fail",
    "multimod_compile",
    "multi_compile",
    "backpack_compile",
    "backpack_compile_fail",
    "backpack_typecheck",
    "backpack_typecheck_fail",
})


class ReuseStoreError(ValueError):
    """A ``--reuse-compile-from`` store failed closed (caller exits 2)."""


def _spawn_env(env: dict[str, str] | None) -> dict[str, str] | None:
    """Worker subprocess env: ``os.environ`` merged with *env* overrides.

    ``GHCRTS`` is always scrubbed: it is a host GHC-runtime knob that
    must never leak into worker JVMs or the drivers they spawn (an
    ambient ``GHCRTS`` breaks ``-rtsopts``-less links downstream).
    """
    if env is None:
        merged = dict(os.environ)
    else:
        merged = dict(os.environ)
        merged.update(env)
    merged.pop("GHCRTS", None)
    return merged


def is_reusable_runner(base_runner: str) -> bool:
    """True when stored verdicts may cover this canonical base runner."""
    return (base_runner or "") in REUSABLE_COMPILE_RUNNERS


def load_reuse_outcomes(path: str | Path, way: str, commit: str) -> dict:
    """Load ``{test_id: status}`` from a ``matrix-run.json`` shard doc.

    Fails closed with :class:`ReuseStoreError` when the file is missing
    or unreadable, is not a JSON object, lacks a dict ``outcomes`` map,
    or its ``way``/``commit`` do not exactly match this run. Unknown
    extra keys are ignored; test ids absent from the map simply run
    live (partial reuse is valid, forged identity is not).
    """
    p = Path(path)
    try:
        raw = p.read_text(encoding="utf-8")
    except OSError as exc:
        raise ReuseStoreError(f"reuse store unreadable: {p}: {exc}") from exc
    try:
        doc = json.loads(raw)
    except json.JSONDecodeError as exc:
        raise ReuseStoreError(f"reuse store malformed JSON: {p}: {exc}") from exc
    if not isinstance(doc, dict):
        raise ReuseStoreError(f"reuse store must be a JSON object: {p}")
    if doc.get("way") != way:
        raise ReuseStoreError(
            f"reuse store way {doc.get('way')!r} != run way {way!r}: {p}")
    if doc.get("commit") != commit:
        raise ReuseStoreError(
            f"reuse store commit {doc.get('commit')!r} != run commit {commit!r}: {p}")
    outcomes = doc.get("outcomes")
    if not isinstance(outcomes, dict):
        raise ReuseStoreError(f"reuse store has no outcomes map: {p}")
    # See Note [B3 Reuse-store single pass]: one pass records the
    # first shape failure and the first vocabulary failure; the shape
    # refusal still precedes any vocabulary refusal, exactly as the
    # old two-loop order did (a non-string value can never reach the
    # vocabulary check, so ``_is_matrix_status`` only sees strings).
    bad_shape = False
    bad_value: str | None = None
    for key, value in outcomes.items():
        if not isinstance(key, str) or not isinstance(value, str):
            bad_shape = True
        elif bad_value is None and not _is_matrix_status(value):
            bad_value = value
    if bad_shape:
        raise ReuseStoreError(
            f"reuse store outcomes must map test ids to statuses: {p}")
    if bad_value is not None:
        raise ReuseStoreError(
            f"reuse store has an unknown status {bad_value!r}: {p}")
    return dict(outcomes)


#: A reuse file carrying anything outside the matrix status vocabulary
#: is forgery or corruption: fail closed, never ingest.
#
# Note [B3 Reuse-store single pass]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# ``load_reuse_outcomes`` validates every outcome entry, so the two
# loops (shape check, then vocabulary check) fold into one pass over
# the outcomes map: each entry is shape-checked and vocabulary-checked
# together before moving on.  Refusal order is preserved — the first
# entry (in document order) that fails either check is the one
# reported — and the accepted vocabularies below are frozensets for
# O(1) lookup instead of per-value tuple scans.
_MATRIX_STATUS_EXACT = frozenset({
    "PASS", "EXPECTED_BROKEN", "UNEXPECTED_PASS",
    "FAIL", "BLOCKED", "SKIPPED",
})
_MATRIX_STATUS_PREFIXES = ("FAIL:", "BLOCKED:", "SKIPPED:")


def _is_matrix_status(value: str) -> bool:
    return value in _MATRIX_STATUS_EXACT or value.startswith(
        _MATRIX_STATUS_PREFIXES)


class _Worker:
    """One persistent resident-worker subprocess (single-flight)."""

    def __init__(self, argv: list[str], spawn_timeout_s: float,
                 env: dict[str, str] | None = None) -> None:
        # ``env`` overrides merge onto ``os.environ``: the worker JVM
        # discovers its install tree from ``GHC_JVM_HOME`` (never
        # ambient tools), so a pool spawned without it would fail every
        # later compile at resource discovery. Callers that need a
        # pinned home pass it here; ``None`` inherits the process env.
        spawn_env = _spawn_env(env)
        try:
            self.proc = subprocess.Popen(
                argv, stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                stderr=subprocess.PIPE, text=True, encoding="utf-8",
                errors="replace", start_new_session=True, env=spawn_env)
        except OSError as exc:
            raise WarmWorkerError(f"worker spawn failed: {exc}") from exc
        self._stderr_tail: deque[str] = deque(maxlen=32)
        self._drain = threading.Thread(target=self._drain_stderr,
                                       name="warm-worker-stderr",
                                       daemon=True)
        self._drain.start()
        self.served = 0
        # Fail fast on a stillborn JVM (bad classpath, missing class):
        # a worker that cannot answer ping within the spawn bound is a
        # spawn failure, never a silent hang for the first compile.
        try:
            self.request({"op": "ping"}, spawn_timeout_s)
        except WarmWorkerError as exc:
            self.kill()
            raise WarmWorkerError(
                f"worker failed its spawn ping: {exc}") from exc

    def _drain_stderr(self) -> None:
        try:
            assert self.proc.stderr is not None
            for line in self.proc.stderr:
                self._stderr_tail.append(line.rstrip("\n")[:500])
        except Exception:  # noqa: BLE001 -- drain must never kill the pool
            pass

    def request(self, payload: dict, wait_s: float) -> dict:
        """Send one JSONL request; return the parsed response object."""
        line = json.dumps(payload, separators=(",", ":"))
        try:
            assert self.proc.stdin is not None
            self.proc.stdin.write(line + "\n")
            self.proc.stdin.flush()
        except (OSError, ValueError) as exc:
            raise WarmWorkerError(f"worker stdin write failed: {exc}") from exc
        assert self.proc.stdout is not None
        ready, _, _ = select.select([self.proc.stdout], [], [], wait_s)
        if not ready:
            raise WarmWorkerTimeout(
                f"no worker response within {wait_s:.1f}s")
        text = self.proc.stdout.readline()
        if text == "":
            raise WarmWorkerError(
                f"worker closed stdout (stderr tail: {self.stderr_tail()!r})")
        text = text.strip()
        if not text:
            raise WarmWorkerError("worker sent an empty response line")
        try:
            response = json.loads(text)
        except json.JSONDecodeError as exc:
            raise WarmWorkerError(
                f"worker sent a non-JSON line: {text[:200]!r}") from exc
        if not isinstance(response, dict):
            raise WarmWorkerError(
                f"worker response is not an object: {text[:200]!r}")
        return response

    def stderr_tail(self) -> str:
        return " | ".join(self._stderr_tail)

    def alive(self) -> bool:
        return self.proc.poll() is None

    def kill(self) -> None:
        try:
            self.proc.kill()
        except (OSError, ProcessLookupError):
            pass
        try:
            # Reap promptly: an unwaited halt (rc 124 self-halt, crash,
            # or retire) would otherwise linger until GC with a
            # ResourceWarning.
            self.proc.wait(timeout=10)
        except Exception:  # noqa: BLE001 -- kill already delivered
            pass
        for stream in (self.proc.stdin, self.proc.stdout, self.proc.stderr):
            try:
                if stream is not None:
                    stream.close()
            except (OSError, ValueError):
                pass


class WarmWorkerError(RuntimeError):
    """A resident worker could not serve a request (respawned by the pool)."""


class WarmWorkerTimeout(WarmWorkerError):
    """A resident worker gave no response line within the bound."""


class SocketWarmTimeout(WarmWorkerTimeout):
    """A socket worker gave no response line within the bound."""


#: Default heap for the persistent socket daemon JVM (spec: ``-Xmx4g``
#: friendly); ``start_socket_worker`` accepts an explicit override.
SOCKET_WORKER_DEFAULT_HEAP = "-Xmx4g"

#: Upper bound on one socket response line. A larger line is wire
#: corruption by definition here (compile stdout is captured in the
#: JSON object, and real driver output is orders of magnitude below
#: this); exceeding it fails closed instead of buffering unboundedly.
SOCKET_MAX_RESPONSE_BYTES = 64 * 1024 * 1024


class SocketWarmClient:
    """One persistent Unix-socket connection to a ``--socket`` worker.

    Framing is the worker's existing JSONL protocol: one JSON object
    per line, UTF-8, {@code \\n}-terminated, in each direction. A
    per-client lock serializes requests so concurrent callers on one
    client cannot interleave a second request before the first
    response (the daemon itself serves many connections from a thread
    pool; independent concurrency wants one client per thread).

    Fail-closed semantics mirror :class:`WarmCompilerPool`:

    * :meth:`request` raises :class:`WarmWorkerError` (or
      :class:`SocketWarmTimeout`) on connect failure, EOF, malformed
      or oversized response, or expiry of the wait bound — and closes
      the connection, because a partially-read line desynchronizes
      the stream; the next request reconnects lazily.
    * :meth:`compile` retries a transport failure exactly once on a
      fresh connection, then returns ``(None, "", <diagnosis>)`` —
      never a fabricated verdict. A worker ``rc == 124`` response is
      returned as-is (the worker halted itself; the caller respawns
      the daemon) and is never retried.
    """

    def __init__(self, socket_path: str | Path,
                 connect_timeout_s: float = 10.0,
                 default_request_timeout_s: float = 120.0) -> None:
        path = str(socket_path)
        if not path:
            raise ValueError("socket_path must not be empty")
        if connect_timeout_s <= 0:
            raise ValueError("connect_timeout_s must be positive")
        if default_request_timeout_s <= 0:
            raise ValueError("default_request_timeout_s must be positive")
        self.socket_path = path
        self._connect_timeout_s = float(connect_timeout_s)
        self._default_request_timeout_s = float(default_request_timeout_s)
        self._sock: socket.socket | None = None
        self._buffer = bytearray()
        self._lock = threading.Lock()
        self._id = 0
        self.served = 0

    # -- connection lifecycle -------------------------------------------

    def _connect_locked(self) -> socket.socket:
        if self._sock is not None:
            return self._sock
        sock = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        sock.settimeout(self._connect_timeout_s)
        try:
            sock.connect(self.socket_path)
        except OSError as exc:
            sock.close()
            raise WarmWorkerError(
                f"socket connect to {self.socket_path!r} failed: {exc}"
            ) from exc
        self._sock = sock
        self._buffer = bytearray()
        return sock

    def _close_locked(self) -> None:
        if self._sock is not None:
            try:
                self._sock.close()
            except OSError:
                pass
            self._sock = None
        self._buffer = bytearray()

    def close(self) -> None:
        """Close the connection (the daemon keeps serving others)."""
        with self._lock:
            self._close_locked()

    def shutdown_server(self, wait_s: float = 10.0) -> dict:
        """Ask the daemon to shut down via its ``shutdown`` op."""
        return self.request({"op": "shutdown"}, wait_s)

    def __enter__(self) -> "SocketWarmClient":
        return self

    def __exit__(self, *exc: object) -> None:
        self.close()

    # -- framing ---------------------------------------------------------

    def _readline_locked(self, sock: socket.socket,
                         deadline: float) -> bytes:
        while True:
            nl = self._buffer.find(b"\n")
            if nl >= 0:
                line = bytes(self._buffer[:nl])
                del self._buffer[:nl + 1]
                return line
            if len(self._buffer) > SOCKET_MAX_RESPONSE_BYTES:
                self._close_locked()
                raise WarmWorkerError(
                    "socket worker response exceeded "
                    f"{SOCKET_MAX_RESPONSE_BYTES} bytes without a newline")
            remaining = deadline - time.monotonic()
            if remaining <= 0:
                self._close_locked()
                raise SocketWarmTimeout(
                    "no socket worker response within the bound")
            sock.settimeout(remaining)
            try:
                chunk = sock.recv(65536)
            except socket.timeout as exc:
                self._close_locked()
                raise SocketWarmTimeout(
                    "no socket worker response within the bound") from exc
            except OSError as exc:
                self._close_locked()
                raise WarmWorkerError(
                    f"socket worker read failed: {exc}") from exc
            if not chunk:
                self._close_locked()
                raise WarmWorkerError("socket worker closed the connection")
            self._buffer.extend(chunk)

    def request(self, payload: dict,
                wait_s: float | None = None) -> dict:
        """Send one JSONL request; return the parsed response object.

        Raises :class:`WarmWorkerError`/:class:`SocketWarmTimeout`
        fail-closed on any transport or framing failure (no retry at
        this layer; see :meth:`compile` for the retrying surface).
        """
        if wait_s is None:
            wait_s = self._default_request_timeout_s
        if wait_s <= 0:
            raise ValueError("wait_s must be positive")
        line = json.dumps(payload, separators=(",", ":")).encode("utf-8") + b"\n"
        with self._lock:
            sock = self._connect_locked()
            try:
                sock.settimeout(self._connect_timeout_s)
                sock.sendall(line)
            except OSError as exc:
                self._close_locked()
                raise WarmWorkerError(
                    f"socket worker write failed: {exc}") from exc
            raw = self._readline_locked(
                sock, time.monotonic() + float(wait_s))
        text = raw.decode("utf-8", errors="replace").strip()
        if not text:
            raise WarmWorkerError("socket worker sent an empty response line")
        try:
            response = json.loads(text)
        except json.JSONDecodeError as exc:
            raise WarmWorkerError(
                f"socket worker sent a non-JSON line: {text[:200]!r}") from exc
        if not isinstance(response, dict):
            raise WarmWorkerError(
                f"socket worker response is not an object: {text[:200]!r}")
        return response

    def ping(self, wait_s: float | None = None) -> dict:
        """Return the daemon's ping response or raise fail-closed."""
        response = self.request({"op": "ping"}, wait_s)
        if response.get("ok") is not True:
            raise WarmWorkerError(
                f"socket worker ping refused: {response!r}")
        return response

    def _next_id(self) -> int:
        with self._lock:
            self._id += 1
            return self._id

    def compile(self, argv: list[str], cwd: str | Path,
                timeout_ms: int = 60000,
                _retries: int = 1) -> tuple[int | None, str, str]:
        """Run one driver argv through the socket daemon.

        Returns ``(rc, stdout, stderr)`` exactly as the cold
        subprocess would (mirroring :meth:`WarmCompilerPool.compile`
        incl. ``rc == 124`` and ``rc is None``); a transport failure
        retries once on a fresh connection and only then fails closed
        as ``(None, "", ...)``.
        """
        if timeout_ms <= 0:
            raise ValueError("timeout_ms must be positive")
        payload = {"id": self._next_id(), "argv": list(argv),
                   "cwd": str(cwd), "timeout_ms": int(timeout_ms)}
        wait_s = max(1.0, int(timeout_ms) / 1000.0 + RESPONSE_SLACK_S)
        attempts_left = _retries
        while True:
            try:
                response = self.request(payload, wait_s)
                break
            except WarmWorkerError as exc:
                if attempts_left <= 0:
                    return None, "", f"socket warm worker failed: {exc}"
                attempts_left -= 1
                self.close()
        try:
            rc = response["rc"]
            stdout = response.get("stdout", "")
            stderr = response.get("stderr", "")
            if not isinstance(rc, int) or isinstance(rc, bool):
                raise WarmWorkerError(f"socket worker rc is not an int: {rc!r}")
            if not isinstance(stdout, str) or not isinstance(stderr, str):
                raise WarmWorkerError("socket worker stdio is not a string")
        except WarmWorkerError as exc:
            return None, "", f"socket warm worker failed: {exc}"
        if rc == TIMEOUT_RC:
            # The daemon halts itself after a request timeout; drop
            # the dead connection so the next request reconnects to a
            # respawned daemon instead of dialing a corpse.
            self.close()
        else:
            self.served += 1
        return rc, stdout, stderr


def socket_worker_argv(java: str = "java", classpath: str | None = None,
                       socket_path: str | Path | None = None,
                       heap: str = SOCKET_WORKER_DEFAULT_HEAP) -> list[str]:
    """Build the ``--socket`` daemon spawn argv; fails closed on shape.

    ``heap`` must be a plain ``-Xmx``/``-Xms`` flag (never a shell
    fragment): a value like ``-Xmx4g; rm ...`` is refused before any
    process exists.
    """
    if not classpath:
        raise ValueError("classpath is required to spawn the socket worker JVM")
    if not socket_path:
        raise ValueError("socket_path is required for --socket mode")
    if not (heap.startswith("-Xmx") or heap.startswith("-Xms")) \
            or any(ch.isspace() for ch in heap) or ";" in heap:
        raise ValueError(f"heap must be a plain -Xmx/-Xms flag, got {heap!r}")
    return [java, heap, "-cp", classpath, RESIDENT_WORKER_MAIN,
            "--socket", str(socket_path)]


class SocketWarmDaemon:
    """A persistent ``--socket`` ResidentSourceWorker daemon process.

    :meth:`start` spawns the JVM, waits (bounded by
    ``startup_timeout_s``) for the socket file to appear, then proves
    liveness with a real ping before returning — a stillborn JVM is a
    spawn error with its stderr tail, never a silent hang. :meth:`stop`
    asks the daemon to shut down over the socket, escalates
    SIGTERM → SIGKILL on the owned process group, and unlinks a
    leftover socket file; it is idempotent.
    """

    def __init__(self, socket_path: str | Path, java: str = "java",
                 classpath: str | None = None,
                 heap: str = SOCKET_WORKER_DEFAULT_HEAP,
                 env: dict[str, str] | None = None,
                 startup_timeout_s: float = 120.0,
                 worker_argv: list[str] | None = None) -> None:
        path = Path(socket_path)
        if not socket_path or not path.is_absolute():
            raise ValueError(
                f"socket_path must be a non-empty absolute path, got {socket_path!r}")
        if startup_timeout_s <= 0:
            raise ValueError("startup_timeout_s must be positive")
        self.socket_path = str(path)
        self._env = dict(env) if env is not None else None
        self._startup_timeout_s = float(startup_timeout_s)
        if worker_argv is None:
            worker_argv = socket_worker_argv(java, classpath, path, heap)
        self._argv = list(worker_argv)
        self._proc: subprocess.Popen | None = None
        self._client: SocketWarmClient | None = None
        self._stderr_tail: deque[str] = deque(maxlen=32)
        self._drain: threading.Thread | None = None

    @property
    def proc(self) -> subprocess.Popen | None:
        return self._proc

    def alive(self) -> bool:
        return self._proc is not None and self._proc.poll() is None

    def stderr_tail(self) -> str:
        return " | ".join(self._stderr_tail)

    def _drain_stderr(self, proc: subprocess.Popen) -> None:
        try:
            assert proc.stderr is not None
            for line in proc.stderr:
                self._stderr_tail.append(line.rstrip("\n")[:500])
        except Exception:  # noqa: BLE001 -- drain must never kill the caller
            pass

    def start(self) -> "SocketWarmDaemon":
        """Spawn the daemon and prove it answers ping (bounded)."""
        if self.alive():
            return self
        sock_path = Path(self.socket_path)
        parent = sock_path.parent
        parent.mkdir(parents=True, exist_ok=True)
        if sock_path.exists() or sock_path.is_symlink():
            if stat.S_ISSOCK(sock_path.lstat().st_mode):
                sock_path.unlink()
            else:
                raise WarmWorkerError(
                    f"socket path exists and is not a socket, refusing: "
                    f"{sock_path}")
        spawn_env = _spawn_env(self._env)
        try:
            proc = subprocess.Popen(
                self._argv, stdin=subprocess.DEVNULL,
                stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                text=True, encoding="utf-8", errors="replace",
                start_new_session=True, env=spawn_env)
        except OSError as exc:
            raise WarmWorkerError(f"socket worker spawn failed: {exc}") from exc
        self._proc = proc
        self._stderr_tail = deque(maxlen=32)
        self._drain = threading.Thread(
            target=self._drain_stderr, args=(proc,),
            name="socket-worker-stderr", daemon=True)
        self._drain.start()
        deadline = time.monotonic() + self._startup_timeout_s
        client = SocketWarmClient(
            self.socket_path,
            connect_timeout_s=min(5.0, self._startup_timeout_s))
        while time.monotonic() < deadline:
            if proc.poll() is not None:
                self._reap()
                raise WarmWorkerError(
                    f"socket worker exited early rc={proc.returncode} "
                    f"(stderr tail: {self.stderr_tail()!r})")
            try:
                client.ping(wait_s=max(0.1, deadline - time.monotonic()))
                break
            except WarmWorkerError:
                client.close()
                time.sleep(0.05)
        else:
            self.stop()
            raise WarmWorkerError(
                f"socket worker did not answer ping within "
                f"{self._startup_timeout_s:.1f}s "
                f"(stderr tail: {self.stderr_tail()!r})")
        self._client = client
        return self

    def client(self) -> SocketWarmClient:
        """The daemon's persistent client (started lazily if needed)."""
        if not self.alive():
            self.start()
        assert self._client is not None
        return self._client

    def compile(self, argv: list[str], cwd: str | Path,
                timeout_ms: int = 60000) -> tuple[int | None, str, str]:
        """Shortcut for ``daemon.client().compile(...)``."""
        return self.client().compile(argv, cwd, timeout_ms)

    def _reap(self) -> None:
        proc = self._proc
        if proc is None:
            return
        for stream in (proc.stdin, proc.stdout, proc.stderr):
            try:
                if stream is not None:
                    stream.close()
            except (OSError, ValueError):
                pass

    def stop(self) -> None:
        """Shut the daemon down (socket op, then TERM, then KILL)."""
        if self._client is not None:
            try:
                self._client.shutdown_server(wait_s=5.0)
            except WarmWorkerError:
                pass
            self._client.close()
            self._client = None
        proc = self._proc
        if proc is not None:
            if proc.poll() is None:
                try:
                    proc.wait(timeout=5)
                except subprocess.TimeoutExpired:
                    proc.terminate()
                    try:
                        proc.wait(timeout=5)
                    except subprocess.TimeoutExpired:
                        proc.kill()
                        try:
                            proc.wait(timeout=10)
                        except Exception:  # noqa: BLE001 -- kill delivered
                            pass
            else:
                try:
                    proc.wait(timeout=10)
                except Exception:  # noqa: BLE001 -- already exited
                    pass
            self._reap()
            self._proc = None
        sock_path = Path(self.socket_path)
        try:
            if sock_path.is_symlink() or sock_path.exists():
                if stat.S_ISSOCK(sock_path.lstat().st_mode):
                    sock_path.unlink()
        except OSError:
            pass

    def __enter__(self) -> "SocketWarmDaemon":
        return self.start()

    def __exit__(self, *exc: object) -> None:
        self.stop()


def start_socket_worker(socket_path: str | Path, **kwargs: object) -> SocketWarmDaemon:
    """Start a :class:`SocketWarmDaemon` and return it (see ``stop``)."""
    daemon = SocketWarmDaemon(socket_path, **kwargs)  # type: ignore[arg-type]
    return daemon.start()


def stop_socket_worker(daemon: SocketWarmDaemon) -> None:
    """Idempotent stop helper for a daemon from :func:`start_socket_worker`."""
    daemon.stop()


class WarmCompilerPool:
    """One persistent resident-worker JVM per calling thread.

    ``worker_argv`` overrides the spawn command (test seam: a stub
    speaking the same JSONL protocol); otherwise the pool spawns
    ``[java, "-cp", classpath, RESIDENT_WORKER_MAIN]``. ``classpath``
    is required for the production spawn. ``recycle_every`` bounds how
    many requests one JVM serves before proactive retirement; values
    below 1 are rejected. ``env`` pins worker-subprocess environment
    entries (notably ``GHC_JVM_HOME``) merged onto ``os.environ``.
    """

    def __init__(self, java: str = "java", classpath: str | None = None,
                 recycle_every: int = 500, spawn_timeout_s: float = 120.0,
                 worker_argv: list[str] | None = None,
                 env: dict[str, str] | None = None) -> None:
        if recycle_every < 1:
            raise ValueError(
                f"recycle_every must be >= 1, got {recycle_every}")
        if worker_argv is None:
            if not classpath:
                raise ValueError("classpath is required to spawn the worker JVM")
            worker_argv = [java, "-cp", classpath, RESIDENT_WORKER_MAIN]
        self._argv = list(worker_argv)
        # Pinned worker-subprocess entries (notably GHC_JVM_HOME)
        # merged onto os.environ at spawn; None inherits the process env.
        self._env = dict(env) if env is not None else None
        self._recycle_every = recycle_every
        self._spawn_timeout_s = spawn_timeout_s
        self._local = threading.local()
        self._lock = threading.Lock()
        self._id = 0
        self.spawn_count = 0
        self._all: set[_Worker] = set()

    @property
    def live_count(self) -> int:
        """Number of tracked workers not yet reaped (supervision)."""
        with self._lock:
            return sum(1 for w in self._all if w.alive())

    def _next_id(self) -> int:
        with self._lock:
            self._id += 1
            return self._id

    def _spawn(self) -> _Worker:
        worker = _Worker(list(self._argv), self._spawn_timeout_s, self._env)
        with self._lock:
            self.spawn_count += 1
            self._all.add(worker)
        return worker

    def _discard(self, worker: _Worker) -> None:
        worker.kill()
        with self._lock:
            self._all.discard(worker)

    def _thread_worker(self) -> _Worker:
        worker = getattr(self._local, "worker", None)
        if worker is None or not worker.alive():
            if worker is not None:
                self._discard(worker)
            worker = self._spawn()
            self._local.worker = worker
        return worker

    def _retire(self) -> None:
        worker = getattr(self._local, "worker", None)
        self._local.worker = None
        if worker is not None:
            self._discard(worker)

    def compile(self, argv: list[str], cwd: str | Path,
                timeout_ms: int = 60000) -> tuple[int | None, str, str]:
        """Run one driver argv through the calling thread's worker.

        Returns ``(rc, stdout, stderr)`` exactly as the cold subprocess
        would; ``rc`` is ``None`` when no worker could be spawned (the
        matrix reports ``BLOCKED:SPAWN_FAILED``), and 124 when the
        request bound fired (the worker halted itself and was
        discarded).
        """
        if timeout_ms <= 0:
            raise ValueError("timeout_ms must be positive")
        payload = {"id": self._next_id(), "argv": list(argv),
                   "cwd": str(cwd), "timeout_ms": int(timeout_ms)}
        wait_s = max(1.0, int(timeout_ms) / 1000.0 + RESPONSE_SLACK_S)
        worker = self._thread_worker()
        try:
            response = worker.request(payload, wait_s)
        except WarmWorkerError:
            # Suspect worker (timeout, EOF, or wire corruption): discard
            # it, respawn once, and retry on the fresh JVM. A retry is
            # safe: each matrix test owns its scratch directory.
            self._retire()
            try:
                worker = self._spawn()
                self._local.worker = worker
                response = worker.request(payload, wait_s)
            except WarmWorkerError as exc:
                self._retire()
                return None, "", f"warm worker failed: {exc}"
        return self._finish(worker, response)

    def probe(self, timeout_ms: int = 60000,
              cwd: str | Path | None = None) -> None:
        """Fail-fast startup health check; raises on any misconfiguration.

        Verifies the worker's effective environment names a real
        ``GHC_JVM_HOME`` install prefix (the JVM discovers its install
        tree from that variable alone -- neither the spawn-time ping
        nor ``--version`` reaches resource discovery, so a smoke
        request without this check would pass and defer the failure
        to every later compile), then serves one trivial ``--version``
        request through the pool. Raises :class:`WarmWorkerError` when
        the home is missing/broken, the worker cannot start, or the
        smoke request is not served cleanly. Callers fail closed
        (exit 2) instead of launching a campaign on a dead pool.
        """
        effective = dict(os.environ)
        if self._env:
            effective.update(self._env)
        home = (effective.get("GHC_JVM_HOME") or "").strip()
        if not home:
            raise WarmWorkerError(
                "worker startup probe refused: GHC_JVM_HOME is not set; "
                "the driver discovers an install tree, never ambient tools")
        if not Path(home).is_dir():
            raise WarmWorkerError(
                f"worker startup probe refused: GHC_JVM_HOME={home!r} "
                "is not an existing directory")
        rc, _out, err = self.compile(["--version"], cwd or os.getcwd(),
                                     timeout_ms)
        if rc is None:
            raise WarmWorkerError(
                f"worker startup probe failed to serve --version: {err}")
        if rc != 0:
            raise WarmWorkerError(
                f"worker startup probe refused --version: rc={rc} {err!r}")

    def _finish(self, worker: _Worker,
                response: dict) -> tuple[int | None, str, str]:
        try:
            rc = response["rc"]
            stdout = response.get("stdout", "")
            stderr = response.get("stderr", "")
            if not isinstance(rc, int) or isinstance(rc, bool):
                raise WarmWorkerError(
                    f"worker rc is not an int: {rc!r}")
            if not isinstance(stdout, str) or not isinstance(stderr, str):
                raise WarmWorkerError("worker stdio is not a string")
        except WarmWorkerError as exc:
            self._retire()
            return None, "", f"warm worker failed: {exc}"
        if rc == TIMEOUT_RC:
            # The worker halts itself after a request timeout (never
            # restored to the protocol stream): discard, respawn lazily.
            self._retire()
        else:
            worker.served += 1
            if worker.served >= self._recycle_every:
                self._retire()
        return rc, stdout, stderr

    def close(self) -> None:
        """Kill every tracked worker from any thread (idempotent).

        The matrix drives the pool from a thread pool, so workers
        belong to many threads; closing only the caller's worker would
        orphan live JVMs. Other threads lazily respawn on next use.
        """
        self._retire()
        with self._lock:
            doomed = list(self._all)
            self._all.clear()
        for worker in doomed:
            worker.kill()

    def __enter__(self) -> "WarmCompilerPool":
        return self

    def __exit__(self, *exc: object) -> None:
        self.close()


def _main_socket(parsed: object) -> int:
    """Smoke the ``--socket`` daemon: start, ping, ``--help``, stop."""
    env: dict[str, str] = {}
    for item in getattr(parsed, "env", []) or []:
        if "=" not in item:
            print(f"testsuite_warm_worker: --env needs KEY=VALUE, got {item!r}",
                  file=sys.stderr)
            return 2
        key, value = item.split("=", 1)
        env[key] = value
    try:
        daemon = SocketWarmDaemon(
            parsed.socket, java=parsed.java,  # type: ignore[attr-defined]
            classpath=parsed.classpath, heap=parsed.heap,  # type: ignore[attr-defined]
            env=env or None)
    except ValueError as exc:
        print(f"testsuite_warm_worker: {exc}", file=sys.stderr)
        return 2
    try:
        daemon.start()
        rc, out, err = daemon.compile(["--help"], os.getcwd(), 60000)
    except WarmWorkerError as exc:
        print(f"testsuite_warm_worker: {exc}", file=sys.stderr)
        return 2
    finally:
        daemon.stop()
    print(f"socket warm worker smoke: rc={rc} stdout={len(out)}B "
          f"stderr={len(err)}B")
    return 0 if rc == 0 else 1


def main(argv: list[str] | None = None) -> int:
    """Smoke the pool: spawn, ping every worker thread, report."""
    import argparse
    ap = argparse.ArgumentParser(description=__doc__,
                                 formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--java", default="java")
    ap.add_argument("--classpath", default=None)
    ap.add_argument("--worker-argv", nargs=argparse.REMAINDER, default=None,
                    help="explicit worker spawn command (overrides --java/--classpath)")
    ap.add_argument("--env", action="append", default=[],
                    metavar="KEY=VALUE",
                    help="extra worker-subprocess environment entry "
                    "(repeatable; notably GHC_JVM_HOME)")
    ap.add_argument("--socket", default=None, metavar="PATH",
                    help="serve via a persistent --socket daemon at PATH "
                    "instead of the stdio pool (absolute path required)")
    ap.add_argument("--heap", default=SOCKET_WORKER_DEFAULT_HEAP,
                    help="socket daemon heap flag (default -Xmx4g)")
    parsed = ap.parse_args(argv)
    if parsed.socket:
        return _main_socket(parsed)
    worker_argv = parsed.worker_argv or None
    env: dict[str, str] = {}
    for item in parsed.env:
        if "=" not in item:
            print(f"testsuite_warm_worker: --env needs KEY=VALUE, got {item!r}",
                  file=sys.stderr)
            return 2
        key, value = item.split("=", 1)
        env[key] = value
    try:
        pool = WarmCompilerPool(java=parsed.java, classpath=parsed.classpath,
                                worker_argv=worker_argv,
                                env=env or None)
    except ValueError as exc:
        print(f"testsuite_warm_worker: {exc}", file=sys.stderr)
        return 2
    try:
        pool.probe()
        rc, out, err = pool.compile(["--help"], ".", 60000)
    except WarmWorkerError as exc:
        print(f"testsuite_warm_worker: {exc}", file=sys.stderr)
        return 2
    finally:
        pool.close()
    print(f"warm worker smoke: rc={rc} stdout={len(out)}B stderr={len(err)}B")
    return 0 if rc == 0 else 1


if __name__ == "__main__":
    raise SystemExit(main())
