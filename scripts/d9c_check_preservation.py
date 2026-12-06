#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Pre-launch and keep-failed artifact preservation for D9c check diagnostics."""
from __future__ import annotations

import hashlib
import os
import re
import shutil
from dataclasses import dataclass
from pathlib import Path
from typing import Iterable, Mapping, Sequence

from d9c_supervision_contract import PRE_LAUNCH_MANIFEST_NAME

_SHA256_HEX_RE = re.compile(r"^[0-9a-f]{64}$")


@dataclass(frozen=True)
class PreservationRecord:
    rel_path: str
    sha256: str
    bytes: int


@dataclass(frozen=True)
class PreservationResult:
    copied: tuple[PreservationRecord, ...]
    manifest_path: Path
    missing: tuple[str, ...]


class PreLaunchPreservationError(RuntimeError):
    pass


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as f:
        for chunk in iter(lambda: f.read(1024 * 1024), b""):
            h.update(chunk)
    return h.hexdigest()


def _validate_allowlist_rel_path(rel: str) -> None:
    if not rel or rel in {".", ".."}:
        raise PreLaunchPreservationError(f"invalid allowlist path: {rel!r}")
    if rel.startswith(("/", "\\")) or rel.startswith("~"):
        raise PreLaunchPreservationError(f"absolute path not allowed: {rel!r}")
    if ".." in Path(rel).parts:
        raise PreLaunchPreservationError(f"path traversal not allowed: {rel!r}")


def _validate_manifest_name(manifest_name: str) -> None:
    name = Path(manifest_name).name
    if name != manifest_name or not name:
        raise PreLaunchPreservationError(f"unsafe manifest name: {manifest_name!r}")
    if name in {".", ".."}:
        raise PreLaunchPreservationError(f"unsafe manifest name: {manifest_name!r}")
    if "/" in name or "\\" in name:
        raise PreLaunchPreservationError(f"unsafe manifest name: {manifest_name!r}")


def _validate_sha256_digest(digest: str, *, context: str) -> None:
    if not _SHA256_HEX_RE.fullmatch(digest):
        raise ValueError(f"invalid sha256 digest in {context}: {digest!r}")


def _resolved_under_root(root: Path, rel: str) -> Path:
    return _resolved_under_resolved_root(root.resolve(), rel)


def _resolved_under_resolved_root(root_resolved: Path, rel: str) -> Path:
    """Resolve *rel* under an already-resolved root (single resolve per batch).

    Identical containment contract to :func:`_resolved_under_root`; the caller
    resolves the root once per batch instead of once per entry.
    """
    candidate = (root_resolved / rel).resolve()
    root_prefix = str(root_resolved) + os.sep
    if str(candidate) != str(root_resolved) and not str(candidate).startswith(root_prefix):
        raise PreLaunchPreservationError(f"destination escape not allowed: {rel!r}")
    return candidate


def format_sha256_manifest(records: Sequence[PreservationRecord]) -> str:
    """Repository SHA256SUMS text convention: `<digest>  ./<relative/path>`."""
    lines: list[str] = []
    seen: set[str] = set()
    for record in sorted(records, key=lambda r: r.rel_path):
        _validate_allowlist_rel_path(record.rel_path)
        _validate_sha256_digest(record.sha256, context=f"manifest entry {record.rel_path}")
        if record.rel_path in seen:
            raise ValueError(f"duplicate manifest path: {record.rel_path}")
        seen.add(record.rel_path)
        lines.append(f"{record.sha256}  ./{record.rel_path}")
    return "\n".join(lines) + ("\n" if lines else "")


def parse_sha256_manifest(text: str) -> dict[str, str]:
    out: dict[str, str] = {}
    for lineno, raw in enumerate(text.splitlines(), start=1):
        line = raw.strip()
        if not line:
            continue
        parts = line.split(None, 1)
        if len(parts) != 2:
            raise ValueError(f"invalid manifest line {lineno}: {raw!r}")
        digest, relpath = parts
        _validate_sha256_digest(digest, context=f"manifest line {lineno}")
        if not relpath.startswith("./"):
            raise ValueError(f"invalid manifest path on line {lineno}: {relpath!r}")
        rel = relpath[2:]
        try:
            _validate_allowlist_rel_path(rel)
        except PreLaunchPreservationError as exc:
            raise ValueError(str(exc)) from exc
        if rel in out:
            raise ValueError(f"duplicate manifest path on line {lineno}: {rel!r}")
        out[rel] = digest
    return out


def verify_sha256_manifest(manifest_path: Path, dest_root: Path) -> None:
    parsed = parse_sha256_manifest(manifest_path.read_text(encoding="utf-8"))
    dest_resolved = dest_root.resolve()
    for rel, want in parsed.items():
        path = _resolved_under_resolved_root(dest_resolved, rel)
        if path.is_symlink():
            raise PreLaunchPreservationError(f"manifest entry must not be symlink: {rel!r}")
        if not path.is_file():
            raise ValueError(f"manifest entry missing file: {rel}")
        got = sha256_file(path)
        if got != want:
            raise ValueError(f"hash mismatch for {rel}: {got} != {want}")


def _prevalidate_expected_source_hashes(
    *,
    source_root: Path,
    allowlist: Sequence[str],
    expected: Mapping[str, Mapping[str, object]],
) -> None:
    source_resolved = source_root.resolve()
    for rel in allowlist:
        spec = expected.get(rel)
        if not isinstance(spec, dict):
            continue
        want = str(spec.get("sha256", ""))
        if not want:
            continue
        _validate_sha256_digest(want, context=f"expected hash for {rel}")
        src = _resolved_under_resolved_root(source_resolved, rel)
        if not src.is_file():
            continue
        got = sha256_file(src)
        if got != want:
            raise PreLaunchPreservationError(
                f"source hash mismatch for {rel}: {got} != {want}"
            )


def copy_allowlisted_paths(
    *,
    source_root: Path,
    dest_root: Path,
    allowlist: Sequence[str],
    expected: Mapping[str, Mapping[str, object]] | None = None,
    manifest_name: str = PRE_LAUNCH_MANIFEST_NAME,
    fail_closed: bool = False,
) -> PreservationResult:
    """Copy allowlisted relative paths under source_root into dest_root preserving bytes."""
    allowlist = list(allowlist)
    _validate_manifest_name(manifest_name)
    # Single-pass validate+probe: roots resolve once per batch (not per entry),
    # and validation errors still precede any missing-artifact report in
    # allowlist order, exactly as the former two-loop sequence produced.
    source_resolved = source_root.resolve()
    dest_resolved = dest_root.resolve()
    missing: list[str] = []
    for rel in allowlist:
        _validate_allowlist_rel_path(rel)
        _resolved_under_resolved_root(source_resolved, rel)
        _resolved_under_resolved_root(dest_resolved, rel)
        if not _resolved_under_resolved_root(source_resolved, rel).is_file():
            missing.append(rel)

    if fail_closed and missing:
        raise PreLaunchPreservationError(f"missing required artifacts: {missing}")

    if fail_closed and expected is not None:
        _prevalidate_expected_source_hashes(
            source_root=source_root,
            allowlist=allowlist,
            expected=expected,
        )

    dest_root.mkdir(parents=True, exist_ok=True)
    copied: list[PreservationRecord] = []
    for rel in allowlist:
        src = _resolved_under_resolved_root(source_resolved, rel)
        if not src.is_file():
            continue
        dst = _resolved_under_resolved_root(dest_resolved, rel)
        dst.parent.mkdir(parents=True, exist_ok=True)
        shutil.copy2(src, dst)
        digest = sha256_file(dst)
        size = dst.stat().st_size
        if expected is not None:
            spec = expected.get(rel)
            if isinstance(spec, dict):
                want = str(spec.get("sha256", ""))
                if want and digest != want:
                    raise PreLaunchPreservationError(
                        f"hash mismatch for {rel}: {digest} != {want}"
                    )
        copied.append(PreservationRecord(rel_path=rel, sha256=digest, bytes=size))

    manifest_path = dest_root / manifest_name
    manifest_path.write_text(format_sha256_manifest(copied), encoding="utf-8")
    return PreservationResult(
        copied=tuple(copied),
        manifest_path=manifest_path,
        missing=tuple(missing),
    )


def preserve_pre_launch_first_pass(
    *,
    first_out_root: Path,
    evidence_first_pass_dir: Path,
    allowlist: Iterable[str],
) -> PreservationResult:
    """Copy first-pass artifacts before launching nix-build --check."""
    return copy_allowlisted_paths(
        source_root=first_out_root,
        dest_root=evidence_first_pass_dir,
        allowlist=list(allowlist),
        manifest_name=PRE_LAUNCH_MANIFEST_NAME,
        fail_closed=True,
    )
