#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Managed warm Pixel daemon pool for the production exe:ghc route.

The runner (trusted harness, outside the sandbox) owns a private
directory holding an AF_UNIX listener and two warm ``exe --daemon``
workers launched under ``sandbox-exec``.  Per-test adapter processes
reach the broker only through the endpoint exported in the driver
env (``GHC_JVM_PIXEL_ENDPOINT``) and only for the exact translated
production argv shape.  The broker forwards each admitted request
once, on the worker's binary stdin/stdout protocol, and never
replays a submitted request: any protocol, epoch-drift, or server
failure discards the worker and surfaces as ``OSError`` to the
client.  Disabled or ineligible requests return ``None`` so the
caller keeps its historical cold route byte-for-byte.

Enablement is exact: ``GHC_JVM_PIXEL_DAEMON=1`` in the runner env,
a managed ``exe-ghc`` production route (``temurin-jar`` /
``graal-jar``), and no dry run.  The pool binds the resolved
executable, sandbox profile, production boot jar (current closure
included), installed companions (RTS classes, native assets,
licenses, BouncyCastle jar, GHC libdir), validator/adapter code,
and this module into a SHA-256 epoch computed in full at pool
startup (before spawn, revalidated after spawn).  Per request the
broker revalidates that startup epoch against a strict metadata
snapshot taken during the startup hash -- path, kind, device,
inode, mode, size, nanosecond mtime/ctime, symlink target and
resolved target, and full directory membership -- before a worker
is reached and again after compilation, before any reply is
returned or the worker is reused.  Snapshot reuse is worker
lifetime scope only: every new pool invocation recomputes the
full SHA-256 binding, and any snapshot mismatch fails closed.
No epoch is ever derived from timestamps alone.
"""
from __future__ import annotations

import contextlib
import hashlib
import json
import os
import queue
import re
import secrets
import shutil
import signal
import stat
import socket
import subprocess
import sys
import tempfile
import threading
import time
from collections.abc import Mapping
from dataclasses import dataclass
from pathlib import Path
from types import SimpleNamespace

__all__ = ["managed_pixel_pool", "run_pixel_request"]

SANDBOX = "/usr/bin/sandbox-exec"
_SANDBOX_REAL = "/usr/bin/sandbox-exec"

PIXEL_DAEMON_ENV = "GHC_JVM_PIXEL_DAEMON"
PIXEL_ENDPOINT_ENV = "GHC_JVM_PIXEL_ENDPOINT"
PIXEL_SERVER_ENV = "GHC_JVM_PIXEL_SERVER"
PIXEL_EPOCH_ENV = "GHC_JVM_PIXEL_EPOCH"
CLIENT_EPOCH_ENV = "GHC_JVM_PIXEL_CLIENT_EPOCH"
PIXEL_TIMING_ENV = "GHC_JVM_PIXEL_TIMING"

BACKEND_DRIVER_ENV = "GHC_JVM_BACKEND_DRIVER"
EXE_GHC_ENV = "GHC_JVM_EXE"
TEST_COMPILER_ENV = "GHC_JVM_TEST_COMPILER"
PROFILE_ENV = "GHC_JVM_TEST_COMPILER_PROFILE"
PRODUCTION_BOOT_JAR_ENV = "GHC_JVM_PRODUCTION_BOOT_JAR"
EXTRA_CLOSURE_JAR_ENV = "GHC_JVM_EXTRA_CLOSURE_JAR"

INSTALLED_ENV_KEYS = (
    "GHC_JVM_GHC_LIBDIR", "GHC_JVM_PRODUCTION_BOOT_JAR",
    "GHC_JVM_RTS_CLASSES", "GHC_JVM_BCPROV_JAR",
    "GHC_JVM_NATIVE_DIR", "GHC_JVM_LICENSES_DIR",
)
_COMPANION_KEYS = tuple(k for k in INSTALLED_ENV_KEYS
                        if k != PRODUCTION_BOOT_JAR_ENV)
_DAEMON_STRIP_KEYS = frozenset({
    "GHC_JVM_USE_GHCD", "GHC_USE_DAEMON", "GHC_JVM_USE_DAEMON",
    "GHC_NO_DAEMON", "GHC_JVM_NO_DAEMON", "GHC_DAEMON_SOCKET",
    "GHC_JVM_DAEMON_SOCKET", "GHC_JVM_RESIDENT_WORKER",
    "GHC_JVM_WORKER_CLASSPATH",
})
_CODE_FILES = (
    "pixel_daemon.py", "ghc_testsuite_compiler_adapter.py",
    "unified_testsuite_argv.py", "production_boot_closure.py",
    "run_upstream_runtests.py",
)

MAX_REQUEST_BYTES = 1048576
MAX_RESPONSE_BYTES = 32 * 1024 * 1024
POOL_WORKERS = 2
STARTUP_TIMEOUT_S = 120.0
REQUEST_TIMEOUT_S = 630.0
CONNECT_TIMEOUT_S = 10.0
STOP_TIMEOUT_S = 10.0
REPLY_WRITE_GRACE_S = 30.0
_QUEUE_POLL_S = 0.1

_ID_RE = re.compile(r"[0-9a-f]{32}")
_EPOCH_RE = re.compile(r"[0-9a-f]{64}")
_RESULT_RE = re.compile(
    rb"pixel-result-v1 ([0-9a-f]{32}) ([0-9a-f]{64}) "
    rb"([0-9]{1,3}) ([0-9]+) ([0-9]+)\n")
_ERROR_RE = re.compile(rb"pixel-error-v1 ([0-9a-f]{32})\n")


def _is_absolute_word(raw: object) -> bool:
    return isinstance(raw, str) and bool(raw) and "\0" not in raw \
        and "\r" not in raw and "\n" not in raw \
        and Path(raw).is_absolute()


def _strip_pixel_env(env: Mapping[str, str]) -> dict[str, str]:
    return {k: v for k, v in env.items()
            if isinstance(k, str) and not k.startswith("GHC_JVM_PIXEL_")}


def _clean_request_env(env: Mapping[str, str]) -> dict[str, str]:
    """Per-request env minus pixel/daemon-routing keys (broker side)."""
    return {k: v for k, v in env.items()
            if isinstance(k, str) and isinstance(v, str)
            and not k.startswith("GHC_JVM_PIXEL_")
            and k not in _DAEMON_STRIP_KEYS and "\0" not in k
            and "\0" not in v}


@dataclass(frozen=True)
class _Binding:
    target: str
    exe: str
    profile: str
    boot: str
    closure: str
    companions: tuple[tuple[str, str], ...]
    prefix: str
    prefix_boot: str = ""


def _arg(args: object, name: str) -> object:
    if args is None:
        return None
    if isinstance(args, Mapping):
        return args.get(name)
    return getattr(args, name, None)


# A snapshot record is a plain tuple:
#   (label, path, kind, l_dev, l_ino, l_mode, l_size, l_mtime_ns,
#    l_ctime_ns, link_target, resolved_path, s_dev, s_ino, s_mode,
#    s_size, s_mtime_ns, s_ctime_ns)
# ``kind`` comes from lstat; the ``s_*`` fields are the follow-stat
# identity (populated for symlinks, mirroring lstat otherwise).
# Absent paths record kind "absent" with -1 numeric fields so a
# later appearance (or disappearance) is itself drift.  Records
# deliberately carry high-resolution ctime: rewriting content and
# restoring mtime (or replacing the file and restoring mtime)
# still changes ctime, and replacement changes inode/device.
_ABSENT = -1


def _absent_record(label: str, path: str) -> tuple:
    return (label, path, "absent", _ABSENT, _ABSENT, _ABSENT,
            _ABSENT, _ABSENT, _ABSENT, "", "",
            _ABSENT, _ABSENT, _ABSENT, _ABSENT, _ABSENT, _ABSENT)


def _entry_record(label: str, path: Path) -> tuple:
    try:
        lst = os.lstat(path)
    except FileNotFoundError:
        return _absent_record(label, str(path))
    except OSError as exc:
        raise OSError("pixel epoch: cannot inspect %s (%s)"
                      % (label, exc)) from exc
    if stat.S_ISLNK(lst.st_mode):
        kind = "link"
    elif stat.S_ISDIR(lst.st_mode):
        kind = "dir"
    elif stat.S_ISREG(lst.st_mode):
        kind = "file"
    else:
        kind = "other"
    target = ""
    resolved = ""
    s_dev, s_ino, s_mode = lst.st_dev, lst.st_ino, lst.st_mode
    s_size, s_mtime, s_ctime = lst.st_size, lst.st_mtime_ns, lst.st_ctime_ns
    if kind == "link":
        try:
            target = os.readlink(path)
        except OSError as exc:
            raise OSError("pixel epoch: cannot read link %s (%s)"
                          % (label, exc)) from exc
        resolved = os.path.realpath(path)
        try:
            followed = os.stat(path)
            s_dev, s_ino, s_mode = (followed.st_dev, followed.st_ino,
                                    followed.st_mode)
            s_size = followed.st_size
            s_mtime = followed.st_mtime_ns
            s_ctime = followed.st_ctime_ns
        except OSError:
            s_dev = s_ino = s_mode = s_size = s_mtime = s_ctime = _ABSENT
    return (label, str(path), kind, lst.st_dev, lst.st_ino, lst.st_mode,
            lst.st_size, lst.st_mtime_ns, lst.st_ctime_ns, target,
            resolved, s_dev, s_ino, s_mode, s_size, s_mtime, s_ctime)


def _digest_record(digest, record: tuple) -> None:
    digest.update(repr(record).encode("utf-8"))
    digest.update(b"\0")


def _hash_file_snapshot(digest, label: str, path: Path) -> tuple:
    """Hash one regular file's bytes, refusing any mid-read change."""
    before = _entry_record(label, path)
    try:
        followed = os.stat(path)
    except OSError as exc:
        raise OSError("pixel epoch: cannot inspect %s (%s)"
                      % (label, exc)) from exc
    if not stat.S_ISREG(followed.st_mode):
        raise OSError("pixel epoch: %s is not a regular file: %s"
                      % (label, path))
    digest.update(label.encode("utf-8"))
    digest.update(b"\0")
    digest.update(str(path).encode("utf-8"))
    digest.update(b"\0")
    digest.update(str(followed.st_size).encode("ascii"))
    digest.update(b"\0")
    counted = 0
    try:
        with path.open("rb") as stream:
            for chunk in iter(lambda: stream.read(1 << 20), b""):
                counted += len(chunk)
                digest.update(chunk)
    except OSError as exc:
        raise OSError("pixel epoch: cannot read %s (%s)"
                      % (label, exc)) from exc
    if counted != followed.st_size:
        raise OSError("pixel epoch: %s changed size during hashing: %s"
                      % (label, path))
    digest.update(b"\0")
    after = _entry_record(label, path)
    if after != before:
        raise OSError("pixel epoch: %s changed during hashing: %s"
                      % (label, path))
    _digest_record(digest, before)
    return before


def _hash_file_into(digest, label: str, path: Path) -> None:
    _hash_file_snapshot(digest, label, path)


def _scan_tree(label: str, root: Path):
    """Stat-only membership scan: root record plus every entry.

    Real subdirectories are descended; symlinked entries (including
    a symlinked root such as an installed libdir) are recorded as
    leaves with their target and resolved follow-stat identity,
    never descended through a second link.
    """
    root_record = _entry_record(label + ":.", root)
    try:
        followed = os.stat(root)
    except OSError as exc:
        raise OSError("pixel epoch: %s is not a directory: %s (%s)"
                      % (label, root, exc)) from exc
    if not stat.S_ISDIR(followed.st_mode):
        raise OSError("pixel epoch: %s is not a directory: %s"
                      % (label, root))
    records = [root_record]
    entries = []

    def walk(dir_path: Path, prefix: str) -> None:
        try:
            with os.scandir(dir_path) as iterator:
                children = sorted(iterator, key=lambda e: e.name)
        except OSError as exc:
            raise OSError("pixel epoch: cannot walk %s (%s)"
                          % (label, exc)) from exc
        for child in children:
            rel = child.name if not prefix else prefix + "/" + child.name
            path = Path(child.path)
            record = _entry_record(label + ":" + rel, path)
            records.append(record)
            entries.append((rel, path, record))
            if record[2] == "dir":
                walk(path, rel)

    walk(root, "")
    return tuple(records), entries


def _hash_tree_snapshot(digest, label: str, root: Path) -> tuple:
    """Hash a tree's file bytes, refusing any mid-hash change."""
    before, entries = _scan_tree(label, root)
    if not entries:
        raise OSError("pixel epoch: %s is empty: %s" % (label, root))
    digest.update(label.encode("utf-8"))
    digest.update(b"\0")
    digest.update(str(root).encode("utf-8"))
    digest.update(b"\0")
    _digest_record(digest, before[0])
    for rel, entry, record in entries:
        digest.update(rel.encode("utf-8"))
        digest.update(b"\0")
        if record[2] == "link":
            digest.update(b"link:")
            digest.update(record[9].encode("utf-8"))
            _digest_record(digest, record)
        elif record[2] == "dir":
            digest.update(b"dir")
            _digest_record(digest, record)
        elif record[2] == "file":
            _hash_file_snapshot(digest, label + ":" + rel, entry)
            continue
        else:
            raise OSError("pixel epoch: %s has a non-regular entry: %s"
                          % (label, entry))
    after, _entries = _scan_tree(label, root)
    if after != before:
        raise OSError("pixel epoch: %s changed during hashing: %s"
                      % (label, root))
    return before


def _hash_tree_into(digest, label: str, root: Path) -> None:
    _hash_tree_snapshot(digest, label, root)


def _collect(binding: _Binding, digest):
    """Snapshot records for every bound input, in binding order.

    With ``digest`` given, also fold every regular file's raw bytes
    (and every record) into it; without, this is a stat-only scan
    that must reproduce the startup snapshot exactly.
    """
    records: list = []

    def add_file(label: str, path: Path) -> None:
        if digest is not None:
            records.append(_hash_file_snapshot(digest, label, path))
        else:
            records.append(_entry_record(label, path))

    def add_absent(label: str) -> None:
        record = _absent_record(label, "")
        records.append(record)
        if digest is not None:
            digest.update(label.encode("utf-8"))
            digest.update(b"\0absent\0")
            _digest_record(digest, record)

    def add_sidecar(label: str, target: str) -> None:
        if not target:
            add_absent(label)
            return
        sidecar = Path(target + ".producer-sha256")
        if digest is not None:
            records.append(
                _hash_file_snapshot(digest, label, sidecar)
                if os.path.lexists(sidecar)
                else _entry_record(label, sidecar))
            if records[-1][2] == "absent":
                digest.update(label.encode("utf-8"))
                digest.update(b"\0absent\0")
                _digest_record(digest, records[-1])
        else:
            records.append(_entry_record(label, sidecar))

    if digest is not None:
        digest.update(b"pixel-daemon-epoch-v2\0")
        digest.update(binding.target.encode("utf-8"))
        digest.update(b"\0")
    sandbox = Path(SANDBOX)
    if digest is not None and not sandbox.is_file():
        raise OSError("pixel epoch: sandbox-exec missing: %s" % sandbox)
    add_file("sandbox", sandbox)
    add_file("exe", Path(binding.exe))
    add_file("profile", Path(binding.profile))
    add_file("boot", Path(binding.boot))
    if binding.prefix_boot:
        add_file("prefix-boot", Path(binding.prefix_boot))
    else:
        add_absent("prefix-boot")
    if binding.closure:
        add_file("extra-closure", Path(binding.closure))
    else:
        add_absent("extra-closure")
    add_sidecar("sidecar:boot", binding.boot)
    add_sidecar("sidecar:prefix-boot", binding.prefix_boot)
    add_sidecar("sidecar:extra-closure", binding.closure)
    for key, raw in binding.companions:
        path = Path(raw)
        if path.is_dir() and not path.is_file():
            if digest is not None:
                records.extend(
                    _hash_tree_snapshot(digest, "asset:" + key, path))
            else:
                tree_records, _entries = _scan_tree("asset:" + key, path)
                records.extend(tree_records)
        else:
            add_file("asset:" + key, path)
    here = Path(__file__).resolve().parent
    for name in _CODE_FILES:
        add_file("code:" + name, here / name)
    return tuple(records)


def _compute_epoch_snapshot(binding: _Binding):
    """Full startup SHA-256 binding plus its metadata snapshot."""
    digest = hashlib.sha256()
    snapshot = _collect(binding, digest)
    return digest.hexdigest(), snapshot


def _compute_epoch(binding: _Binding) -> str:
    """SHA-256 over every bound asset's raw bytes (never timestamps).

    Always a full recomputation: callers that need per-request
    revalidation use :func:`_validate_snapshot` against the
    snapshot captured by :func:`_compute_epoch_snapshot`.
    """
    return _compute_epoch_snapshot(binding)[0]


def _validate_snapshot(binding: _Binding, snapshot: tuple) -> None:
    """Fail closed unless bound inputs still match ``snapshot``."""
    rebuilt = _collect(binding, None)
    if rebuilt != tuple(snapshot):
        raise OSError("pixel epoch: bound inputs drifted from the "
                      "startup snapshot")


def _resolve_binding(args: object, env: Mapping[str, str]):
    """Bound production route, or ``None`` when disabled/ineligible.

    Raises ``OSError``/``ValueError`` for an enabled route whose
    pinned assets are missing or disagree; the pool wrapper turns
    that into a stripped (cold) driver env, never a partial pool.
    """
    if sys.platform != "darwin" or not hasattr(socket, "AF_UNIX"):
        return None
    sandbox = Path(SANDBOX)
    if not sandbox.is_file() or not os.access(sandbox, os.X_OK):
        return None
    target = _arg(args, "target")
    if not isinstance(target, str) or target not in ("temurin-jar", "graal-jar"):
        return None
    if _arg(args, "dry_run"):
        return None
    hc = _arg(args, "hc")
    if hc is not None and str(hc) and Path(str(hc)).name != \
            "ghc_testsuite_compiler_adapter.py":
        return None
    driver = env.get(BACKEND_DRIVER_ENV, "")
    if not isinstance(driver, str) or driver.strip() != "exe-ghc":
        return None
    exe_raw = ""
    for key in (EXE_GHC_ENV, TEST_COMPILER_ENV):
        raw = env.get(key, "")
        if isinstance(raw, str) and raw.strip():
            if exe_raw and Path(raw).resolve() != Path(exe_raw).resolve():
                raise OSError("pixel pool: %s and %s disagree"
                              % (EXE_GHC_ENV, TEST_COMPILER_ENV))
            exe_raw = raw.strip()
    if not _is_absolute_word(exe_raw):
        return None
    exe_word = Path(exe_raw)
    if exe_word.name != "ghc" or exe_word.parent.name not in ("bin", "stage1"):
        return None
    try:
        exe = exe_word.resolve(strict=True)
    except (OSError, RuntimeError) as exc:
        raise OSError("pixel pool: cannot resolve exe %s" % exe_word) from exc
    if not exe.is_file() or not os.access(exe, os.X_OK):
        return None
    lexical_kind = "stage1" if exe_word.parent.name == "stage1" else "installed"
    assets: dict[str, Path] = {}
    if lexical_kind == "installed":
        here = str(Path(__file__).resolve().parent)
        if here not in sys.path:
            sys.path.insert(0, here)
        try:
            from unified_testsuite_argv import validated_exe_ghc
        except Exception as exc:
            raise OSError("pixel pool: installed layout validator "
                          "unavailable") from exc
        _kind, found = validated_exe_ghc(exe, "installed", dict(env))
        assets = {k: Path(v) for k, v in (found or {}).items()}
    boot_raw = env.get(PRODUCTION_BOOT_JAR_ENV, "")
    if isinstance(boot_raw, str) and boot_raw.strip():
        if not _is_absolute_word(boot_raw.strip()):
            raise OSError("pixel pool: boot jar is not absolute")
        boot = Path(boot_raw.strip()).absolute()
    elif assets:
        boot = assets[PRODUCTION_BOOT_JAR_ENV]
    else:
        return None
    if not boot.is_file() or boot.stat().st_size <= 0:
        raise OSError("pixel pool: boot jar missing or empty: %s" % boot)
    # Installed merged-boot lane: the prefix boot jar is a selected
    # input of the merged archive, so bind it separately whenever
    # the effective boot jar is a different file.
    prefix_boot = ""
    if assets and PRODUCTION_BOOT_JAR_ENV in assets:
        candidate = assets[PRODUCTION_BOOT_JAR_ENV]
        if os.path.realpath(candidate) != os.path.realpath(boot):
            prefix_boot = str(candidate)
    profile_raw = env.get(PROFILE_ENV, "")
    if not (isinstance(profile_raw, str) and profile_raw.strip()):
        for attr in ("sandbox_profile", "profile"):
            candidate = _arg(args, attr)
            if isinstance(candidate, str) and candidate.strip():
                profile_raw = candidate
                break
    if not _is_absolute_word(profile_raw) \
            or not Path(profile_raw).is_file():
        return None
    profile = Path(profile_raw).resolve(strict=True)
    closure = ""
    closure_raw = env.get(EXTRA_CLOSURE_JAR_ENV, "")
    if isinstance(closure_raw, str) and closure_raw.strip():
        if not _is_absolute_word(closure_raw.strip()):
            raise OSError("pixel pool: closure jar is not absolute")
        closure_path = Path(closure_raw.strip()).absolute()
        if not closure_path.is_file() or closure_path.stat().st_size <= 0:
            raise OSError("pixel pool: closure jar missing or empty")
        closure = str(closure_path)
    companions: dict[str, str] = {}
    for key in _COMPANION_KEYS:
        if key in assets:
            companions[key] = str(assets[key])
            continue
        raw = env.get(key, "")
        if isinstance(raw, str) and raw.strip():
            if not _is_absolute_word(raw.strip()):
                raise OSError("pixel pool: %s is not absolute" % key)
            path = Path(raw.strip()).absolute()
            if key == "GHC_JVM_BCPROV_JAR":
                if not path.is_file():
                    raise OSError("pixel pool: %s missing" % key)
            elif not path.is_dir():
                raise OSError("pixel pool: %s is not a directory" % key)
            companions[key] = str(path)
    return _Binding(target=target, exe=str(exe), profile=str(profile),
                    boot=str(boot), closure=closure,
                    companions=tuple(sorted(companions.items())),
                    prefix=str(exe.parent.parent),
                    prefix_boot=prefix_boot)


def _client_gone(fd) -> bool:
    """True when the client socket is readable at EOF/HUP or invalid.

    The broker protocol is one request line followed by silence from
    the client, so any readability after admission means the client
    has closed (EOF) or errored; there is never legitimate extra data.
    """
    try:
        fd = int(fd)
    except (TypeError, ValueError):
        return False
    if fd < 0:
        return False
    import select
    try:
        ready, _, _ = select.select([fd], [], [], 0)
    except (OSError, ValueError):
        return True
    return bool(ready)


class _FdReader:
    """Deadline-bounded buffered reader over a dup'd pipe/socket fd.

    The reader owns an ``os.dup`` of the caller's fd, so closing the
    caller's file object (e.g. ``proc.stdout`` in ``_Worker.kill``)
    can never close the numeric fd an active reader is selecting or
    reading on; only :meth:`close` on this reader retires its dup.
    """

    def __init__(self, fd: int) -> None:
        self._fd = os.dup(fd)
        self._buf = bytearray()
        self._closed = False
        self._close_lock = threading.Lock()

    def close(self) -> None:
        with self._close_lock:
            if self._closed:
                return
            self._closed = True
            fd = self._fd
        try:
            os.close(fd)
        except OSError:
            pass

    def _fill(self, deadline: float, cancel_fd=None) -> None:
        # Never hand a concurrently closed fd number back to read().
        # The operation owns its reference across select and read, while
        # shutdown can still terminate the child to wake this reader.
        import select
        with self._close_lock:
            if self._closed:
                raise OSError("pixel daemon: reader closed")
            fd = os.dup(self._fd)
        try:
            watch = [fd] if cancel_fd is None else [fd, cancel_fd]
            while True:
                remaining = deadline - time.monotonic()
                if remaining <= 0:
                    raise OSError("pixel daemon: timed out reading worker")
                ready, _, _ = select.select(watch, [], [], remaining)
                if cancel_fd is not None and cancel_fd in ready:
                    raise OSError("pixel daemon: client disconnected")
                if fd not in ready:
                    raise OSError("pixel daemon: timed out reading worker")
                try:
                    chunk = os.read(fd, 65536)
                    break
                except BlockingIOError:
                    continue
        finally:
            os.close(fd)
        if not chunk:
            raise OSError("pixel daemon: worker closed its output")
        self._buf.extend(chunk)

    def readline(self, limit: int, deadline: float,
                 cancel_fd=None) -> bytes:
        while True:
            done = self._buf.find(b"\n")
            if done >= 0:
                if done + 1 > limit:
                    raise OSError("pixel daemon: oversized line")
                line = bytes(self._buf[:done + 1])
                del self._buf[:done + 1]
                return line
            if len(self._buf) > limit:
                raise OSError("pixel daemon: oversized line")
            self._fill(deadline, cancel_fd)

    def read_exact(self, count: int, deadline: float,
                   cancel_fd=None) -> bytes:
        while len(self._buf) < count:
            self._fill(deadline, cancel_fd)
        data = bytes(self._buf[:count])
        del self._buf[:count]
        return data


def _write_all(fd: int, data: bytes, deadline: float,
               cancel_fd=None) -> None:
    import select
    # A writable pipe can accept only part of a frame. Keep the actual
    # write nonblocking so both the deadline and cancellation stay live.
    os.set_blocking(fd, False)
    view = memoryview(data)
    while view:
        remaining = deadline - time.monotonic()
        if remaining <= 0:
            raise OSError("pixel daemon: timed out writing worker")
        watch_read = []
        if cancel_fd is not None and cancel_fd != fd:
            watch_read.append(cancel_fd)
        readable, writable, _ = select.select(
            watch_read, [fd], [], remaining)
        if cancel_fd is not None and cancel_fd in readable:
            raise OSError("pixel daemon: client disconnected")
        if not writable:
            raise OSError("pixel daemon: timed out writing worker")
        try:
            sent = os.write(fd, view)
        except BlockingIOError:
            continue
        if sent <= 0:
            raise OSError("pixel daemon: worker closed its input")
        view = view[sent:]


def _sanitize_daemon_env(env: Mapping[str, str], binding: _Binding,
                         epoch: str) -> dict[str, str]:
    """Clean compiler env for a daemon child, then pin our assets.

    Prefer the adapter's ``compiler_environment`` (the maintained
    sanitizer) when it is importable and a JAVA_HOME is bound;
    otherwise mirror its exclusion set here.  Either way every
    ``GHC_JVM_PIXEL_*`` and daemon-routing key is stripped before
    the server markers are set, so a worker can never recurse.
    """
    clean: dict[str, str] | None = None
    java_home = env.get("JAVA_HOME", "")
    if _is_absolute_word(java_home):
        try:
            here = str(Path(__file__).resolve().parent)
            if here not in sys.path:
                sys.path.insert(0, here)
            import ghc_testsuite_compiler_adapter as adapter_mod
            target = SimpleNamespace(prefix=Path(binding.prefix),
                                     java_home=Path(java_home))
            clean = dict(adapter_mod.compiler_environment(env, target))
        except Exception:
            clean = None
    if clean is None:
        excluded = {
            "JAVA_TOOL_OPTIONS", "JDK_JAVA_OPTIONS", "_JAVA_OPTIONS",
            "JAVA_OPTIONS", "JDK_ALTERNATE_VM", "JRE_HOME",
            "_JAVA_SR_SIGNUM", "_JAVA_LAUNCHER_DEBUG", "CLASSPATH",
            "GHCRTS", "GHC_PACKAGE_PATH", "PYTHONPATH", "PYTHONHOME",
            "LD_PRELOAD", "LD_LIBRARY_PATH", "GHC_JVM_PROFILE",
            "GHC_JVM_HOME", "JAVA_HOME", "NIX_CONFIG", "NIX_REMOTE",
            "NPM_TOKEN", "CARGO_REGISTRY_TOKEN",
        }
        clean = {}
        for key, value in env.items():
            if not isinstance(key, str) or not isinstance(value, str):
                continue
            upper = key.upper()
            if upper in excluded or upper.startswith(
                    ("DYLD_", "LD_", "GHC_JVM_TEST_")):
                continue
            if "TOKEN" in upper and upper not in ("PATH",):
                continue
            clean[key] = value
        clean["GHC_JVM_HOME"] = binding.prefix
        clean["JAVA_HOME"] = java_home if _is_absolute_word(java_home) \
            else clean.get("JAVA_HOME", "")
        if not clean["JAVA_HOME"]:
            clean.pop("JAVA_HOME", None)
    clean = {k: v for k, v in clean.items()
             if not k.startswith("GHC_JVM_PIXEL_")
             and k not in _DAEMON_STRIP_KEYS
             and isinstance(k, str) and isinstance(v, str)
             and "\0" not in k and "\0" not in v}
    clean["GHC_ENVIRONMENT"] = "-"
    for key, value in binding.companions:
        clean[key] = value
    clean[PRODUCTION_BOOT_JAR_ENV] = binding.boot
    if binding.closure:
        clean[EXTRA_CLOSURE_JAR_ENV] = binding.closure
    clean[PIXEL_SERVER_ENV] = "1"
    clean[PIXEL_EPOCH_ENV] = epoch
    return clean


class _Worker:
    def __init__(self, index: int, proc, reader: _FdReader,
                 err_handle) -> None:
        self.index = index
        self.proc = proc
        self.reader = reader
        self.err_handle = err_handle
        self.dead = False
        self._kill_lock = threading.Lock()

    def request(self, payload: dict, timeout_s: float, cancel_fd=None):
        deadline = time.monotonic() + timeout_s
        line = json.dumps(payload, sort_keys=True,
                          separators=(",", ":"),
                          ensure_ascii=False).encode("utf-8") + b"\n"
        if len(line) > MAX_REQUEST_BYTES:
            raise OSError("pixel daemon: request exceeds size bound")
        with self._kill_lock:
            if self.dead or self.proc.poll() is not None:
                raise OSError("pixel daemon: worker exited early")
            fd = os.dup(self.proc.stdin.fileno())
        try:
            _write_all(fd, line, deadline, cancel_fd)
        finally:
            os.close(fd)
        header = self.reader.readline(512, deadline, cancel_fd)
        match = _RESULT_RE.fullmatch(header)
        if match is None:
            raise OSError("pixel daemon: malformed worker result line")
        req_id = match.group(1).decode("ascii")
        epoch = match.group(2).decode("ascii")
        if req_id != payload["id"] or epoch != payload["epoch"]:
            raise OSError("pixel daemon: worker reply id/epoch mismatch")
        rc = int(match.group(3))
        out_len = int(match.group(4))
        err_len = int(match.group(5))
        if rc > 255 or out_len + err_len > MAX_RESPONSE_BYTES:
            raise OSError("pixel daemon: worker reply exceeds bounds")
        if payload["merged"] and err_len != 0:
            raise OSError("pixel daemon: merged reply carries stderr")
        body = self.reader.read_exact(out_len + err_len, deadline,
                                       cancel_fd)
        return rc, body[:out_len], body[out_len:]

    def kill(self) -> None:
        with self._kill_lock:
            if self.dead:
                return
            self.dead = True
            self._kill_locked()

    def _kill_locked(self) -> None:
        proc = self.proc
        try:
            if proc.stdin is not None:
                proc.stdin.close()
        except OSError:
            pass
        try:
            if proc.poll() is None:
                os.killpg(proc.pid, signal.SIGTERM)
        except (OSError, ProcessLookupError):
            pass
        try:
            proc.wait(timeout=STOP_TIMEOUT_S)
        except subprocess.TimeoutExpired:
            try:
                os.killpg(proc.pid, signal.SIGKILL)
            except (OSError, ProcessLookupError):
                pass
            try:
                proc.wait(timeout=STOP_TIMEOUT_S)
            except subprocess.TimeoutExpired:
                pass
        try:
            if proc.stdout is not None:
                proc.stdout.close()
        except OSError:
            pass
        self.reader.close()
        try:
            self.err_handle.close()
        except OSError:
            pass


class _PixelPool:
    def __init__(self, binding: _Binding, base_env: Mapping[str, str],
                 epoch: str, snapshot: tuple = ()) -> None:
        self.binding = binding
        self.epoch = epoch
        # Worker-lifetime only: never shared across pool invocations.
        self._snapshot = tuple(snapshot)
        self._daemon_env = _sanitize_daemon_env(base_env, binding, epoch)
        timing = base_env.get(PIXEL_TIMING_ENV, "")
        self._timing_path = timing if _is_absolute_word(timing) else ""
        self._timing_lock = threading.Lock()
        self._lock = threading.Lock()
        self._workers: set[_Worker] = set()
        self._idle: queue.Queue[_Worker] = queue.Queue()
        self._dead = False
        self._closed = False
        self._next_index = 0
        self._dir = ""
        self._listener = None
        self._thread = None

    @property
    def endpoint(self) -> str:
        return os.path.join(self._dir, "pixel.sock")

    def _timing(self, message: str) -> None:
        if not self._timing_path:
            return
        try:
            with self._timing_lock:
                with open(self._timing_path, "a", encoding="utf-8") as fh:
                    fh.write(message + "\n")
        except OSError:
            pass

    def _spawn(self) -> _Worker:
        with self._lock:
            index = self._next_index
            self._next_index += 1
        err_path = os.path.join(self._dir, "worker-%d.stderr" % index)
        err_handle = open(err_path, "wb")
        try:
            proc = subprocess.Popen(
                [SANDBOX, "-f", self.binding.profile,
                 self.binding.exe, "--daemon"],
                stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                stderr=err_handle, env=self._daemon_env,
                cwd=self._dir, bufsize=0, start_new_session=True)
        except BaseException:
            err_handle.close()
            raise
        try:
            reader = _FdReader(proc.stdout.fileno())
        except BaseException:
            proc.kill()
            proc.wait()
            err_handle.close()
            raise
        worker = _Worker(index, proc, reader, err_handle)
        # Register before the ready handshake, rechecking shutdown
        # under the same lock, so a concurrent stop()/discard-all
        # snapshot always includes (and kills) this in-flight worker.
        with self._lock:
            unavailable = self._dead or self._closed
            if not unavailable:
                self._workers.add(worker)
        if unavailable:
            worker.kill()
            raise OSError("pixel daemon: pool closed during spawn")
        try:
            deadline = time.monotonic() + STARTUP_TIMEOUT_S
            ready = worker.reader.readline(512, deadline)
            expected = ("pixel-ready-v1 %s\n" % self.epoch).encode("ascii")
            if ready != expected:
                raise OSError("pixel daemon: malformed ready line")
            if proc.poll() is not None:
                raise OSError("pixel daemon: worker exited at startup")
            try:
                _validate_snapshot(self.binding, self._snapshot)
            except OSError as exc:
                raise OSError("pixel daemon: epoch drift at startup") \
                    from exc
        except BaseException:
            self._discard(worker)
            raise
        return worker

    def start(self) -> str:
        self._dir = tempfile.mkdtemp(prefix="px-")
        os.chmod(self._dir, 0o700)
        endpoint = self.endpoint
        if len(endpoint.encode("utf-8")) > 100:
            raise OSError("pixel daemon: socket path too long")
        listener = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        try:
            listener.bind(endpoint)
            os.chmod(endpoint, 0o600)
            listener.listen(64)
            listener.settimeout(0.5)
            self._listener = listener
            for _ in range(POOL_WORKERS):
                self._idle.put(self._spawn())
        except BaseException:
            listener.close()
            self.stop()
            raise
        self._thread = threading.Thread(target=self._accept_loop,
                                        name="pixel-daemon-broker",
                                        daemon=True)
        self._thread.start()
        return endpoint

    def _accept_loop(self) -> None:
        while not self._closed:
            try:
                conn, _addr = self._listener.accept()
            except socket.timeout:
                continue
            except OSError:
                return
            thread = threading.Thread(target=self._handle_client,
                                      args=(conn,), daemon=True)
            thread.start()

    def _discard(self, worker: _Worker) -> None:
        with self._lock:
            self._workers.discard(worker)
        worker.kill()

    def _discard_all(self) -> None:
        with self._lock:
            self._dead = True
            workers = list(self._workers)
            self._workers.clear()
        while True:
            try:
                self._idle.get_nowait()
            except queue.Empty:
                break
        for worker in workers:
            worker.kill()

    @staticmethod
    def _send_error(fd: int, req_id: str) -> None:
        if not _ID_RE.fullmatch(req_id or ""):
            req_id = "0" * 32
        line = ("pixel-error-v1 %s\n" % req_id).encode("ascii")
        try:
            _write_all(fd, line, time.monotonic() + CONNECT_TIMEOUT_S)
        except OSError:
            pass

    def _handle_client(self, conn) -> None:
        req_id = "0" * 32
        started = time.monotonic()
        reader = None
        reply_attempted = False
        try:
            fd = conn.fileno()
            reader = _FdReader(fd)
            deadline = started + REQUEST_TIMEOUT_S
            raw = reader.readline(MAX_REQUEST_BYTES + 1, deadline)
            try:
                payload = json.loads(raw.decode("utf-8"))
            except (UnicodeDecodeError, json.JSONDecodeError) as exc:
                raise OSError("pixel daemon: malformed request") from exc
            if not isinstance(payload, dict) or set(payload) != {
                    "id", "epoch", "cwd", "args", "env", "merged",
                    "exe", "profile"}:
                raise OSError("pixel daemon: malformed request fields")
            req_id = payload["id"]
            if not isinstance(req_id, str) or not _ID_RE.fullmatch(req_id):
                raise OSError("pixel daemon: malformed request id")
            if payload["epoch"] != self.epoch:
                raise OSError("pixel daemon: request epoch mismatch")
            for field in ("exe", "profile"):
                word = payload[field]
                if (not _is_absolute_word(word) or
                        str(Path(word).resolve(strict=True)) !=
                        getattr(self.binding, field)):
                    raise OSError("pixel daemon: request %s mismatch" % field)
            cwd = payload["cwd"]
            if not _is_absolute_word(cwd):
                raise OSError("pixel daemon: request cwd not absolute")
            req_args = payload["args"]
            if not isinstance(req_args, list) or not req_args \
                    or not all(isinstance(a, str) for a in req_args):
                raise OSError("pixel daemon: malformed request args")
            if req_args[:4] == ["--make", "--target=jvm",
                                "--rts-abi=production", "--boot-jar"] \
                    and len(req_args) >= 5:
                if req_args[4] != self.binding.boot:
                    raise OSError("pixel daemon: request boot mismatch")
            elif req_args[:3] == ["--target=jvm",
                                  "--rts-abi=production", "--boot-jar"] \
                    and len(req_args) >= 5 \
                    and _bare_c_oneshot_tail(req_args):
                if req_args[3] != self.binding.boot:
                    raise OSError("pixel daemon: request boot mismatch")
            else:
                raise OSError("pixel daemon: unbound request args")
            req_env = payload["env"]
            if not isinstance(req_env, dict) or not all(
                    isinstance(k, str) and isinstance(v, str)
                    for k, v in req_env.items()):
                raise OSError("pixel daemon: malformed request env")
            merged = payload["merged"]
            if not isinstance(merged, bool):
                raise OSError("pixel daemon: malformed merged flag")
            with self._lock:
                dead = self._dead or self._closed
            if dead:
                raise OSError("pixel daemon: pool is unavailable")
            # Short-poll the idle queue so pool death (_discard_all /
            # stop) and client disconnect wake queued handlers promptly
            # instead of sleeping until the request deadline.  The
            # client-liveness recheck covers the race with checkout.
            worker = None
            while True:
                if _client_gone(fd):
                    raise OSError("pixel daemon: client disconnected")
                with self._lock:
                    if self._dead or self._closed:
                        raise OSError("pixel daemon: pool is unavailable")
                remaining = deadline - time.monotonic()
                if remaining <= 0:
                    raise OSError("pixel daemon: no worker available")
                try:
                    worker = self._idle.get(
                        timeout=min(_QUEUE_POLL_S, remaining))
                    break
                except queue.Empty:
                    continue
            # Recheck after the wait: never submit a request whose
            # client has gone away, and never submit to a worker the
            # pool has since discarded or shut down.
            with self._lock:
                pool_gone = self._dead or self._closed
            if _client_gone(fd) or pool_gone or worker.dead:
                if pool_gone or worker.dead:
                    self._discard(worker)
                else:
                    self._idle.put(worker)
                raise OSError("pixel daemon: client disconnected")
            # Validate after checkout. A queued request may have waited
            # for an entire compile since it arrived.
            checked_out = time.monotonic()
            try:
                _validate_snapshot(self.binding, self._snapshot)
            except OSError as exc:
                self._discard_all()
                raise OSError("pixel daemon: epoch drift") from exc
            if _client_gone(fd):
                self._idle.put(worker)
                raise OSError("pixel daemon: client disconnected")
            forward_env = _clean_request_env(req_env)
            for key, value in self.binding.companions:
                forward_env[key] = value
            forward_env[PRODUCTION_BOOT_JAR_ENV] = self.binding.boot
            if self.binding.closure:
                forward_env[EXTRA_CLOSURE_JAR_ENV] = self.binding.closure
            forward = {"id": req_id, "epoch": self.epoch, "cwd": cwd,
                       "args": req_args, "env": forward_env,
                       "merged": merged}
            try:
                started_compile = time.monotonic()
                rc, out, err = worker.request(
                    forward, deadline - started_compile, cancel_fd=fd)
            except BaseException:
                self._discard(worker)
                if not _client_gone(fd):
                    self._send_error(fd, req_id)
                self._timing("pixel-request id=%s error=worker-failed "
                             "elapsed_ms=%d" % (req_id, int(
                                 (time.monotonic() - started) * 1000)))
                self._replace_worker()
                return
            compiled = time.monotonic()
            # Drift during compilation voids the reply: discard the
            # worker and pool, return no partial result.
            try:
                _validate_snapshot(self.binding, self._snapshot)
            except OSError:
                self._discard(worker)
                self._discard_all()
                self._send_error(fd, req_id)
                self._timing("pixel-request id=%s error=epoch-drift "
                             "elapsed_ms=%d" % (req_id, int(
                                 (time.monotonic() - started) * 1000)))
                return
            header = ("pixel-result-v1 %s %s %d %d %d\n"
                      % (req_id, self.epoch, rc, len(out), len(err))
                      ).encode("ascii")
            finished = time.monotonic()
            self._timing("pixel-request id=%s rc=%d elapsed_ms=%d "
                         "epoch_ms=%d queue_ms=%d compiler_ms=%d"
                         % (req_id, rc, (finished - started) * 1000,
                            ((started_compile - checked_out)
                             + (finished - compiled)) * 1000,
                            (checked_out - started) * 1000,
                            (compiled - started_compile) * 1000))
            if not worker.dead and not self._closed:
                self._idle.put(worker)
            else:
                self._discard(worker)
            # The client waits REQUEST_TIMEOUT_S + 30s from its send,
            # so the final frame gets that extended deadline rather
            # than whatever is left of the compile deadline.  Once
            # the attempt starts, a failure may have sent a partial
            # frame: never append an error frame after it (the client
            # would count those bytes as body), just close.
            reply_attempted = True
            _write_all(fd, header + out + err,
                       deadline + REPLY_WRITE_GRACE_S)
        except BaseException:
            if not reply_attempted and not _client_gone(conn.fileno()):
                self._send_error(conn.fileno(), req_id)
            self._timing("pixel-request id=%s error=rejected elapsed_ms=%d"
                         % (req_id, int((time.monotonic() - started) * 1000)))
        finally:
            if reader is not None:
                reader.close()
            try:
                conn.close()
            except OSError:
                pass

    def _replace_worker(self) -> None:
        with self._lock:
            if self._dead or self._closed:
                return
        try:
            worker = self._spawn()
        except Exception:
            return
        with self._lock:
            unavailable = self._dead or self._closed
            if not unavailable:
                self._idle.put(worker)
        if unavailable:
            self._discard(worker)

    def stop(self) -> None:
        with self._lock:
            if self._closed:
                return
            self._closed = True
            workers = list(self._workers)
            self._workers.clear()
        if self._listener is not None:
            try:
                self._listener.close()
            except OSError:
                pass
            self._listener = None
        for worker in workers:
            worker.kill()
        if self._thread is not None:
            self._thread.join(timeout=STOP_TIMEOUT_S)
            self._thread = None
        if self._dir:
            shutil.rmtree(self._dir, ignore_errors=True)
            self._dir = ""


@contextlib.contextmanager
def managed_pixel_pool(args, env):
    """Yield the driver env for one managed Pixel run.

    The yielded env is a new dict: ``env`` minus every stale
    ``GHC_JVM_PIXEL_*`` value, plus ``GHC_JVM_PIXEL_ENDPOINT`` when
    (and only when) the pool is enabled and both workers are ready
    before the context yields.  Older daemon/worker keys are
    preserved untouched.  Any binding, epoch, or startup failure
    yields the stripped env (cold route), never a partial pool.
    """
    base: dict[str, str] = {}
    if env is not None:
        try:
            base = {str(k): v for k, v in dict(env).items()
                    if isinstance(v, str)}
        except (TypeError, ValueError):
            base = {}
    stripped = _strip_pixel_env(base)
    if base.get(PIXEL_DAEMON_ENV) != "1":
        yield stripped
        return
    pool = None
    try:
        binding = _resolve_binding(args, base)
        if binding is not None:
            epoch, snapshot = _compute_epoch_snapshot(binding)
            pool = _PixelPool(binding, base, epoch, snapshot)
            endpoint = pool.start()
    except Exception as exc:
        if pool is not None:
            pool.stop()
        print("pixel_daemon: pool unavailable (%s); continuing cold"
              % (exc,), file=sys.stderr)
        yield stripped
        return
    if pool is None:
        yield stripped
        return
    driver_env = dict(stripped)
    driver_env[PIXEL_ENDPOINT_ENV] = endpoint
    driver_env[CLIENT_EPOCH_ENV] = epoch
    try:
        yield driver_env
    finally:
        pool.stop()


_BARE_C_SEP_FLAGS = (
    "-package", "-package-id", "-package-name", "-package-db",
    "-ignore-package", "-hide-package",
    "-trusted-package", "-trust-package-id", "-distrust-package")
_BARE_C_NUMERIC_FLAGS = (
    "-dppr-cols", "-dppr-user-length", "-dunique-increment",
    "-dinitial-unique", "-fmax-worker-args", "-fmax-relevant-binds",
    "-fcontext-stack", "-fsimpl-tick-factor", "-fmax-pmcheck-models",
    "-fmax-pmcheck-transitions")
_BARE_C_CLAIM_FLAGS = _BARE_C_SEP_FLAGS + (
    "-dinline-check", "-drule-check", "-i", "-I", "-D", "-U")
# Exact observed no-operand spellings only (cc011 lane + ordinary
# selectors).  Arbitrary -f/-d spellings never match.
_BARE_C_PLAIN_EXACT = frozenset((
    "-cpp", "-threaded", "-debug", "-smp", "-prof", "-rtsopts",
    "-rtsopts-all", "-no-user-package-db", "-no-global-package-db",
    "-clear-package-db", "-eventlog", "-O", "-Os", "-v", "-N", "-g",
    "-Wall", "-Wcompat", "-Werror", "-Werror=compat", "-dcore-lint",
    "-dstg-lint", "-dcmm-lint", "-dno-debug-output",
    "-fno-dump-with-ways", "-fno-warn-missed-specialisations",
    "-fshow-warning-groups", "-fdiagnostics-color=never",
    "-fno-diagnostics-show-caret", "-fprint-error-index-links=never"))


def _bare_c_numeric(payload: str) -> bool:
    """Digits with at most one leading sign (repeated signs refuse)."""
    digits = payload[1:] if payload[:1] in ("+", "-") else payload
    return digits.isascii() and digits.isdigit()


def _bare_c_plain(token: str) -> bool:
    """Exact list, short numerics, strict -X/-D/-U families."""
    if not token.isascii():
        return False
    if token in _BARE_C_PLAIN_EXACT:
        return True
    if len(token) == 3 and token[:2] in ("-O", "-v", "-g") \
            and token[2].isdigit():
        return True
    if token.startswith("-N") and token[2:].isdigit():
        return True
    if token.startswith("-X") and len(token) > 2 and token[2].isalpha() \
            and all(c.isalnum() or c in "_-" for c in token[2:]):
        return True
    if token.startswith(("-D", "-U")) and len(token) > 2 \
            and (token[2].isalpha() or token[2] == "_") \
            and not any(c.isspace() or c in "/\\" for c in token):
        _head, eq, payload = token.partition("=")
        return not eq or bool(payload) and payload[0] not in "-+"
    return False


def _bare_c_oneshot_tail(tail) -> bool:
    """Minimal bare -c tail: prefix, one -c, one .hs/.lhs root,
    claimed non-dash operands of exact claim flags, sep/numeric
    =/glued forms (one optional sign), attached -i dot/absolute
    paths, attached -I non-dash payloads, exact/strict plain
    spellings.  All else (arbitrary -d/-f, glued/dangling package
    selectors, modes, outputs, plugins, responses) stays cold.
    Canonical predicate: adapter delegates; Haskell mirrors."""
    if not isinstance(tail, (list, tuple)) or len(tail) < 6:
        return False
    if list(tail[:3]) != ["--target=jvm", "--rts-abi=production",
                          "--boot-jar"]:
        return False
    boot = tail[3]
    if not isinstance(boot, str) or not boot or boot.startswith("-") \
            or any(c in boot for c in "\0\r\n\t"):
        return False
    sources = compiles = 0
    index = 4
    while index < len(tail):
        token = tail[index]
        if not isinstance(token, str) or not token or "\0" in token:
            return False
        if token == "-c":
            compiles += 1
            index += 1
            continue
        if token in _BARE_C_CLAIM_FLAGS:
            if index + 1 >= len(tail):
                return False
            operand = tail[index + 1]
            if not isinstance(operand, str) or not operand \
                    or operand.startswith(("-", "@")) or "\0" in operand:
                return False
            index += 2
            continue
        if token in _BARE_C_NUMERIC_FLAGS:
            if index + 1 >= len(tail) \
                    or not isinstance(tail[index + 1], str) \
                    or not _bare_c_numeric(tail[index + 1]):
                return False
            index += 2
            continue
        verdict = None
        for flag, numeric in [(f, False) for f in _BARE_C_SEP_FLAGS] \
                + [(f, True) for f in _BARE_C_NUMERIC_FLAGS]:
            if token.startswith(flag + "="):
                payload = token[len(flag) + 1:]
                verdict = _bare_c_numeric(payload) if numeric else \
                    bool(payload) and not payload.startswith("-") \
                    and "\0" not in payload
                break
            if numeric and token.startswith(flag) and token != flag:
                verdict = _bare_c_numeric(token[len(flag):])
                break
        if verdict is not None:
            if not verdict:
                return False
            index += 1
            continue
        if token.startswith("-i") and len(token) > 2 \
                and token[2] in "./" \
                and not any(c.isspace() for c in token):
            index += 1
            continue
        if token.startswith("-I") and len(token) > 2 \
                and token[2] not in "-@" \
                and not any(c.isspace() for c in token):
            index += 1
            continue
        if token.startswith("@"):
            return False
        if not token.startswith("-"):
            if token.endswith((".hs", ".lhs")):
                sources += 1
                index += 1
                continue
            return False
        if _bare_c_plain(token):
            index += 1
            continue
        return False
    return compiles == 1 and sources == 1


def _eligible_argv(argv: object):
    """Translated production tail, or ``None`` when ineligible."""
    if not isinstance(argv, (list, tuple)) or len(argv) < 9:
        return None
    if not all(isinstance(a, str) for a in argv):
        return None
    if argv[0] not in (SANDBOX, _SANDBOX_REAL):
        return None
    if argv[1] != "-f" or not _is_absolute_word(argv[2]):
        return None
    exe = Path(argv[3])
    if not _is_absolute_word(argv[3]) or exe.name != "ghc" \
            or exe.parent.name not in ("bin", "stage1"):
        return None
    if list(argv[4:8]) == ["--make", "--target=jvm",
                           "--rts-abi=production", "--boot-jar"]:
        if not _is_absolute_word(argv[8]):
            return None
    elif len(argv) >= 10 and list(argv[4:7]) == [
            "--target=jvm", "--rts-abi=production", "--boot-jar"] \
            and _is_absolute_word(argv[7]) \
            and _bare_c_oneshot_tail(list(argv[4:])):
        pass
    else:
        return None
    if "--daemon" in argv:
        return None
    # Note [Compile-time RTS brackets take the cold route]
    # An exact ``+RTS``/``-RTS`` bracket names the compiler process's
    # own RTS options, consumed before ``main`` on the cold route
    # (bare ``-rtsopts`` maps to ``RtsOptsAll`` in pinned Session.hs,
    # so unsafe ``-K`` applies there).  A resident worker's RTS
    # predates the request and cannot consume it, so bracketed argv
    # is warm-ineligible and stays cold byte-for-byte.
    if "+RTS" in argv[4:] or "-RTS" in argv[4:]:
        return None
    return list(argv[4:])


def run_pixel_request(argv, env, merged):
    """Run one admitted compile through the warm pool, or ``None``.

    ``None`` means disabled/ineligible (the caller keeps its cold
    route).  A real compiler reply returns
    ``subprocess.CompletedProcess`` with byte stdout/stderr (stderr
    empty when ``merged``).  Any broker/worker protocol failure
    after admission raises ``OSError``; the request is never
    replayed, locally or by the broker.
    """
    if not isinstance(merged, bool):
        return None
    tail = _eligible_argv(argv)
    if tail is None:
        return None
    if not isinstance(env, Mapping):
        return None
    endpoint = env.get(PIXEL_ENDPOINT_ENV, "")
    if not _is_absolute_word(endpoint):
        return None
    request_env: dict[str, str] = {}
    for key, value in env.items():
        if not isinstance(key, str) or not isinstance(value, str):
            return None
        if key.startswith("GHC_JVM_PIXEL_"):
            continue
        request_env[key] = value
    try:
        cwd = os.getcwd()
    except OSError:
        return None
    if not Path(cwd).is_absolute():
        return None
    req_id = secrets.token_hex(16)
    epoch = env.get(CLIENT_EPOCH_ENV, "")
    if not _EPOCH_RE.fullmatch(epoch):
        raise OSError("pixel daemon: missing or malformed client epoch")
    payload = {"id": req_id, "epoch": epoch, "cwd": cwd, "args": tail,
               "exe": argv[3], "profile": argv[2],
               "env": request_env, "merged": merged}
    line = json.dumps(payload, sort_keys=True, separators=(",", ":"),
                      ensure_ascii=False).encode("utf-8") + b"\n"
    if len(line) > MAX_REQUEST_BYTES:
        raise OSError("pixel daemon: request exceeds size bound")
    deadline = time.monotonic() + REQUEST_TIMEOUT_S + 30.0
    sock = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    reader = None
    try:
        sock.settimeout(CONNECT_TIMEOUT_S)
        sock.connect(endpoint)
        sock.settimeout(None)
        fd = sock.fileno()
        _write_all(fd, line, deadline)
        reader = _FdReader(fd)
        header = reader.readline(512, deadline)
        if _ERROR_RE.fullmatch(header):
            raise OSError("pixel broker rejected the pixel request")
        match = _RESULT_RE.fullmatch(header)
        if match is None:
            raise OSError("pixel daemon: malformed broker reply")
        if match.group(1).decode("ascii") != req_id:
            raise OSError("pixel daemon: broker reply id mismatch")
        if match.group(2).decode("ascii") != epoch:
            raise OSError("pixel daemon: broker reply epoch mismatch")
        rc = int(match.group(3))
        out_len = int(match.group(4))
        err_len = int(match.group(5))
        if rc > 255 or out_len + err_len > MAX_RESPONSE_BYTES:
            raise OSError("pixel daemon: broker reply exceeds bounds")
        if merged and err_len != 0:
            raise OSError("pixel daemon: merged reply carries stderr")
        body = reader.read_exact(out_len + err_len, deadline)
    except OSError:
        raise
    except Exception as exc:
        raise OSError("pixel daemon: broker request failed") from exc
    finally:
        if reader is not None:
            reader.close()
        sock.close()
    return subprocess.CompletedProcess(
        args=list(argv), returncode=rc, stdout=body[:out_len],
        stderr=body[out_len:])
