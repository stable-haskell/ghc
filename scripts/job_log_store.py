#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Full compressed local job-log archive with a 7-day TTL (Lane 84).

Stdlib only (+ optional ``zstd`` CLI): finished builder logs are fetched
whole from the remote Mac and stored compressed under::

    /tmp/jvm-ghc-events/builders/logs/<job_id>.log.zst  (zstd -q -3)
    /tmp/jvm-ghc-events/builders/logs/<job_id>.log.gz   (gzip fallback)

``zstd`` is used when :func:`shutil.which` finds it on ``PATH``; otherwise
stdlib :mod:`gzip` is the fallback. Writes are atomic (temp file in the
same directory + :func:`os.replace`). Files older than
:const:`TTL_SECONDS` (7 days) are pruned on every save.

Reads prefer ``.log.zst`` then ``.log.gz`` then legacy plain ``.log``.
``tail_lines=None`` returns the full log (``truncated=False``), otherwise
the last ``N`` lines (``truncated = total_lines > N``).

Invalid job ids (anything outside ``^[A-Za-z0-9._-]{1,80}$``), corrupt
archives, and missing files all fail closed (``None`` / empty) without
raising.
"""

from __future__ import annotations

import gzip
import os
import re
import shlex
import shutil
import subprocess
import tempfile
import time
from pathlib import Path

JOB_ID_RE = re.compile(r"^[A-Za-z0-9._-]{1,80}$")
LOG_DIR = Path("/tmp/jvm-ghc-events/builders/logs")
TTL_SECONDS = 7 * 86400
MAX_REMOTE_BYTES = 32 * 1024 * 1024  # 32 MB safety cap on SSH fetches


def _valid_job_id(job_id: str) -> bool:
    return bool(JOB_ID_RE.match(str(job_id or "")))


def _resolve_dir(log_dir: Path | str | None) -> Path:
    if log_dir is None:
        env = os.environ.get("JVM_GHC_BUILDER_LOGS")
        if env:
            return Path(env)
        return LOG_DIR
    return Path(log_dir)


def prune_expired_logs(log_dir: Path | str | None = None,
                       ttl_seconds: float = TTL_SECONDS) -> int:
    """Delete ``.log`` / ``.log.zst`` / ``.log.gz`` files older than TTL."""
    base = _resolve_dir(log_dir)
    removed = 0
    try:
        entries = list(base.iterdir())
    except OSError:
        return 0
    cutoff = time.time() - float(ttl_seconds)
    for entry in entries:
        try:
            if not entry.is_file():
                continue
            if entry.suffix not in (".log", ".zst", ".gz"):
                continue
            name = entry.name
            if not (name.endswith(".log") or name.endswith(".log.zst")
                    or name.endswith(".log.gz")):
                continue
            try:
                if entry.stat().st_mtime >= cutoff:
                    continue
            except OSError:
                continue
            try:
                entry.unlink()
                removed += 1
            except OSError:
                continue
        except OSError:
            continue
    return removed


def _zstd_available() -> bool:
    try:
        return shutil.which("zstd") is not None
    except Exception:
        return False


def save_full_log(job_id: str, raw_bytes: bytes,
                  log_dir: Path | str | None = None) -> Path:
    """Compress and atomically store the full log for *job_id*."""
    jid = str(job_id or "")
    if not _valid_job_id(jid):
        raise ValueError(f"invalid job id {job_id!r}")
    base = _resolve_dir(log_dir)
    base.mkdir(parents=True, exist_ok=True)
    data = bytes(raw_bytes or b"")
    if _zstd_available():
        dest = base / f"{jid}.log.zst"
        fd, tmp = tempfile.mkstemp(dir=str(base),
                                   prefix=f".{jid}.", suffix=".log.zst.tmp")
        try:
            with os.fdopen(fd, "wb") as fh:
                try:
                    proc = subprocess.run(
                        ["zstd", "-q", "-3", "-c"],
                        input=data, capture_output=True, timeout=120)
                except (OSError, subprocess.SubprocessError) as exc:
                    raise OSError(f"zstd compress failed: {exc}") from exc
                if proc.returncode != 0:
                    raise OSError("zstd compress failed "
                                  f"(rc={proc.returncode})")
                fh.write(proc.stdout or b"")
                fh.flush()
                try:
                    os.fsync(fh.fileno())
                except OSError:
                    pass
            os.replace(tmp, dest)
        except Exception:
            try:
                os.unlink(tmp)
            except OSError:
                pass
            raise
    else:
        dest = base / f"{jid}.log.gz"
        fd, tmp = tempfile.mkstemp(dir=str(base),
                                   prefix=f".{jid}.", suffix=".log.gz.tmp")
        try:
            with os.fdopen(fd, "wb") as fh:
                fh.write(gzip.compress(data, compresslevel=6))
                fh.flush()
                try:
                    os.fsync(fh.fileno())
                except OSError:
                    pass
            os.replace(tmp, dest)
        except Exception:
            try:
                os.unlink(tmp)
            except OSError:
                pass
            raise
    try:
        prune_expired_logs(base, TTL_SECONDS)
    except Exception:
        pass
    return dest


def _read_candidates(job_id: str,
                     base: Path) -> list[tuple[Path, str]]:
    jid = str(job_id or "")
    return [(base / f"{jid}.log.zst", "zst"),
            (base / f"{jid}.log.gz", "gz"),
            (base / f"{jid}.log", "none")]


def _decompress(path: Path, kind: str) -> bytes | None:
    try:
        if kind == "zst":
            proc = subprocess.run(["zstd", "-dc", str(path)],
                                  capture_output=True, timeout=60)
            if proc.returncode != 0:
                return None
            return bytes(proc.stdout or b"")
        if kind == "gz":
            try:
                return gzip.decompress(path.read_bytes())
            except (OSError, EOFError, ValueError):
                return None
        return path.read_bytes()
    except (OSError, subprocess.SubprocessError, ValueError):
        return None


def read_cached_log(job_id: str, tail_lines: int | None = 400,
                    log_dir: Path | str | None = None
                    ) -> tuple[str | None, Path | None, int, bool]:
    """Return ``(text, path, total_lines, truncated)`` (never raises).

    ``text``/``path`` are ``None`` when no valid cache exists. ``kind``
    failures (corrupt archive, unreadable file) fail closed to the next
    candidate, then to ``(None, None, 0, False)``.
    """
    jid = str(job_id or "")
    if not _valid_job_id(jid):
        return (None, None, 0, False)
    base = _resolve_dir(log_dir)
    if tail_lines is not None:
        try:
            tail_lines = int(tail_lines)
        except (TypeError, ValueError):
            return (None, None, 0, False)
        if tail_lines < 0:
            return (None, None, 0, False)
    for path, kind in _read_candidates(jid, base):
        try:
            if not path.is_file():
                continue
        except OSError:
            continue
        raw = _decompress(path, kind)
        if raw is None:
            continue
        try:
            text = raw.decode("utf-8", errors="replace")
        except Exception:
            continue
        # Note [B3 single splitlines pass]: the tail slice used to split
        # the decoded text twice (once for the total, once for the slice).
        # One split feeds both the count and the ``[-N:]`` window.
        lines = text.splitlines() if text else []
        total = len(lines)
        if tail_lines is None:
            return (text, path, total, False)
        if total <= tail_lines:
            return (text, path, total, False)
        return ("\n".join(lines[-tail_lines:]) + "\n",
                path, total, True)
    return (None, None, 0, False)


def cache_format(path: Path | None) -> str:
    """Archive format label for a cache path (``zstd``/``gzip``/``none``)."""
    if path is None:
        return "none"
    name = str(path.name)
    if name.endswith(".log.zst"):
        return "zstd"
    if name.endswith(".log.gz"):
        return "gzip"
    return "none"


def archive_remote_log(job_id: str, host: str, remote_log: str,
                       repo_dir: Path | str,
                       log_dir: Path | str | None = None) -> Path | None:
    """Fetch the FULL remote log (capped at 32 MB) and archive it locally.

    Never raises: returns the archive path or ``None``.
    """
    jid = str(job_id or "")
    if not _valid_job_id(jid):
        return None
    host_s = str(host or "")
    remote_s = str(remote_log or "")
    if not host_s or not remote_s:
        return None
    try:
        ssh = str(Path(str(repo_dir)) / "scripts" / "remote_ssh.sh")
        # ``head -c`` caps the transfer; the DONE trailer is at the very
        # end so piping through head keeps the newest bytes only when the
        # log exceeds the cap (bounded, never OOMs the cockpit host).
        cmd = (f"cat {shlex.quote(remote_s)} 2>/dev/null "
               f"| head -c {MAX_REMOTE_BYTES}")
        proc = subprocess.run(
            ["timeout", "20", ssh, host_s, cmd],
            cwd=str(repo_dir), capture_output=True, timeout=60)
        blob = proc.stdout or b""
        if not blob:
            return None
        return save_full_log(jid, bytes(blob), log_dir)
    except Exception:
        return None
