#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Shared incremental javac cache & triad hygiene helpers (INV-QUAL-007).

Avoids redundant full ``javac`` rebuilds across foundation triads when the
Java sources, classpath jars/directories, and javac toolchain match a cached
content hash, while locking concurrency safely with ``fcntl.flock``.
Also provides a fast static check banning slow ``git log -S`` scans inside
new foundation triads.
"""

from __future__ import annotations

import fcntl
import hashlib
import json
import os
import re
import shutil
import subprocess
from pathlib import Path
from typing import Iterable, Sequence

REPO_ROOT = Path(__file__).resolve().parents[2]
DEFAULT_CACHE_ROOT = REPO_ROOT / ".build" / "test-javac-cache"

_BANNED_GIT_LOG_S_RE = re.compile(r'git[^\n]*\blog\b[^\n]*[\s\'"]-S(?:[\s\'"]|\b)')


def resolve_javac(explicit: str | None = None) -> str:
    """Resolve javac from explicit arg, JAVA_HOME, or PATH without nested Nix."""
    if explicit:
        if os.path.isfile(explicit) and os.access(explicit, os.X_OK):
            return explicit
        raise FileNotFoundError(f"javac not executable: {explicit}")
    java_home = os.environ.get("JAVA_HOME", "").strip()
    if java_home:
        cand = Path(java_home) / "bin" / "javac"
        if cand.is_file() and os.access(str(cand), os.X_OK):
            return str(cand)
    found = shutil.which("javac")
    if found:
        return found
    raise FileNotFoundError(
        "javac not found in JAVA_HOME or PATH; enter nix develop or pass explicit path"
    )


def _hash_path_entries(h: "hashlib._Hash", entry: Path) -> None:
    if not entry.exists():
        h.update(f"missing:{entry}\n".encode("utf-8"))
        return
    if entry.is_file():
        st = entry.stat()
        h.update(f"file:{entry}:{st.st_size}:{st.st_mtime_ns}\n".encode("utf-8"))
        return
    for root, dirs, files in os.walk(entry):
        dirs.sort()
        for fn in sorted(files):
            p = Path(root) / fn
            if fn.endswith(".class") or fn.endswith(".jar"):
                st = p.stat()
                h.update(f"cls:{p}:{st.st_size}:{st.st_mtime_ns}\n".encode("utf-8"))


def compute_javac_key(
    sources: Sequence[Path],
    classpath: Sequence[Path],
    javac_bin: str,
    release: str,
    extra_flags: Sequence[str],
) -> str:
    """Compute a deterministic SHA-256 key over source bytes + cp + toolchain."""
    h = hashlib.sha256()
    h.update(f"javac:{os.path.realpath(javac_bin)}\n".encode("utf-8"))
    h.update(f"release:{release}\n".encode("utf-8"))
    h.update(("flags:" + "\0".join(extra_flags) + "\n").encode("utf-8"))
    for src in sorted(Path(s).resolve() for s in sources):
        h.update(f"src:{src}\n".encode("utf-8"))
        h.update(src.read_bytes())
        h.update(b"\n")
    for cp in classpath:
        _hash_path_entries(h, Path(cp).resolve())
    return h.hexdigest()[:24]


def cached_javac(
    sources: Sequence[str | Path],
    classpath: Sequence[str | Path] = (),
    release: str = "25",
    extra_flags: Sequence[str] = ("-Xlint:all", "-Werror"),
    cache_root: str | Path | None = None,
    javac_bin: str | None = None,
    timeout_s: float = 120.0,
) -> Path:
    """Compile *sources* once per content-hash key and return the class directory.

    Thread/process safe via ``fcntl.flock``. Raises ``ValueError`` on empty
    sources or missing source files, and ``RuntimeError`` when ``javac`` fails.
    """
    src_paths = [Path(s).resolve() for s in sources]
    if not src_paths:
        raise ValueError("cached_javac requires at least one source file")
    for p in src_paths:
        if not p.is_file():
            raise ValueError(f"cached_javac source does not exist: {p}")
    cp_paths = [Path(c) for c in classpath]
    javac = resolve_javac(javac_bin)
    key = compute_javac_key(src_paths, cp_paths, javac, str(release), extra_flags)
    root = Path(cache_root) if cache_root is not None else DEFAULT_CACHE_ROOT
    root.mkdir(parents=True, exist_ok=True)
    target_dir = root / key
    stamp = target_dir / ".stamp.json"
    if stamp.is_file():
        return target_dir

    lock_file = root / f"{key}.lock"
    with open(lock_file, "w", encoding="utf-8") as lf:
        fcntl.flock(lf.fileno(), fcntl.LOCK_EX)
        if stamp.is_file():
            return target_dir
        tmp_dir = root / f".tmp-{key}-{os.getpid()}"
        shutil.rmtree(tmp_dir, ignore_errors=True)
        tmp_dir.mkdir(parents=True, exist_ok=True)
        cmd = [javac, "--release", str(release), *extra_flags, "-d", str(tmp_dir)]
        if cp_paths:
            cmd.extend(["-cp", os.pathsep.join(str(c) for c in cp_paths)])
        cmd.extend(str(s) for s in src_paths)
        proc = subprocess.run(
            cmd, capture_output=True, text=True, timeout=timeout_s, check=False
        )
        if proc.returncode != 0:
            shutil.rmtree(tmp_dir, ignore_errors=True)
            raise RuntimeError(
                f"cached_javac failed (rc={proc.returncode}): {proc.stderr or proc.stdout}"
            )
        shutil.rmtree(target_dir, ignore_errors=True)
        os.replace(str(tmp_dir), str(target_dir))
        (target_dir / ".stamp.json").write_text(
            json.dumps({"key": key, "sources": [str(s) for s in src_paths]}, sort_keys=True),
            encoding="utf-8",
        )
    return target_dir


def find_banned_git_log_s(paths: Iterable[str | Path]) -> list[tuple[str, int, str]]:
    """Return ``(path, lineno, line)`` violations using slow ``git log -S``."""
    hits: list[tuple[str, int, str]] = []
    for raw in paths:
        p = Path(raw)
        if not p.is_file():
            continue
        for idx, line in enumerate(p.read_text(encoding="utf-8", errors="replace").splitlines(), 1):
            if _BANNED_GIT_LOG_S_RE.search(line):
                hits.append((str(p), idx, line.strip()))
    return hits
