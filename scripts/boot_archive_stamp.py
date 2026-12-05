#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Deterministic compiler+RTS digest stamping for `boot-archive.jar`.

Computes two deterministic SHA-256 digests over the JVM-hosted Haskell
compiler (`jvm/compiler/src/`) and runtime (`jvm/rts/src/`):

- ``compiler_rts_source_sha256``: over the sorted relative paths plus
  contents of every ``jvm/compiler/src/**/*.java`` and
  ``jvm/rts/src/**/*.java`` file. Usable before and after ``javac``.
- ``compiler_rts_bytecode_sha256``: over compiled ``.class`` entries
  under ``.build/jvm/compiler`` and ``.build/jvm/rts`` when present
  (falling back to ``ghc-jvm-compiler.jar`` / ``ghc-jvm-rts.jar``
  entries, and finally to the source digest when no build output
  exists yet so staleness stays checkable pre-``javac``).

Subcommands:

- ``compute [--root <repo>]`` prints both digests as JSON.
- ``stamp --evidence <producer-evidence.txt> [--closure-dir <dir>]``
  idempotently appends or refreshes the two ``key: hex`` stamp lines
  in ``producer-evidence.txt`` (every pre-existing line is preserved
  byte-for-byte) and writes ``.producer-compiler-rts.sha256`` into
  the closure directory when one is given and exists.
- ``check --evidence <producer-evidence.txt> [--closure-dir <dir>]``
  exits ``0`` with ``"status": "fresh"`` when the recorded stamps
  match the current digests, else exits ``2`` (or ``0`` with
  ``--warn-only``) with ``"status": "stale"`` or ``"unstamped"`` and
  a diagnostic naming recorded vs current digests.

Only the standard library is used: stamping and checking never need a
JVM, a network, or a built tree.
"""
from __future__ import annotations

import argparse
import hashlib
import json
import sys
import zipfile
from pathlib import Path

SOURCE_SHA_KEY = "compiler_rts_source_sha256"
BYTECODE_SHA_KEY = "compiler_rts_bytecode_sha256"
STAMP_KEYS = (SOURCE_SHA_KEY, BYTECODE_SHA_KEY)
CLOSURE_FILENAME = ".producer-compiler-rts.sha256"

SOURCE_DIRS = (Path("jvm/compiler/src"), Path("jvm/rts/src"))
BUILD_COMPILER_DIR = Path(".build/jvm/compiler")
BUILD_RTS_DIR = Path(".build/jvm/rts")
BUILD_COMPILER_JAR = Path(".build/jvm/ghc-jvm-compiler.jar")
BUILD_RTS_JAR = Path(".build/jvm/ghc-jvm-rts.jar")

STATUS_FRESH = "fresh"
STATUS_STALE = "stale"
STATUS_UNSTAMPED = "unstamped"


class StampError(Exception):
    """A stamping/check failure with an actionable message."""


def default_root() -> Path:
    """Repository root holding this script (``scripts/`` parent)."""
    return Path(__file__).resolve().parents[1]


def _collect_files(base: Path, rel_dir: Path, suffix: str) -> list[tuple[str, bytes]]:
    """Read every ``suffix`` file under ``base/rel_dir`` (sorted, POSIX rel)."""
    directory = base / rel_dir
    if not directory.is_dir():
        return []
    out: list[tuple[str, bytes]] = []
    try:
        candidates = sorted(directory.rglob(f"*{suffix}"))
    except OSError as exc:
        raise StampError(f"cannot scan {directory} for *{suffix} files: {exc}")
    for path in candidates:
        if not path.is_file():
            continue
        try:
            rel = path.relative_to(base).as_posix()
        except ValueError as exc:
            raise StampError(f"cannot relativize {path} under {base}: {exc}")
        try:
            out.append((rel, path.read_bytes()))
        except OSError as exc:
            raise StampError(f"cannot read {path}: {exc}")
    return out


def collect_java_sources(root: Path) -> list[tuple[str, bytes]]:
    """Sorted ``(relpath, bytes)`` pairs for compiler+RTS ``.java`` sources."""
    files: list[tuple[str, bytes]] = []
    for rel_dir in SOURCE_DIRS:
        files.extend(_collect_files(root, rel_dir, ".java"))
    files.sort(key=lambda item: item[0])
    return files


def digest_entries(entries: list[tuple[str, bytes]]) -> str:
    """Deterministic SHA-256 over sorted ``(relpath, bytes)`` entries."""
    digest = hashlib.sha256()
    for rel, data in sorted(entries, key=lambda item: item[0]):
        digest.update(rel.encode("utf-8"))
        digest.update(b"\x00")
        digest.update(data)
        digest.update(b"\x00")
    return digest.hexdigest()


def _collect_class_files(root: Path) -> list[tuple[str, bytes]]:
    """Sorted ``.class`` entries under ``.build/jvm/{compiler,rts}``."""
    files: list[tuple[str, bytes]] = []
    for rel_dir in (BUILD_COMPILER_DIR, BUILD_RTS_DIR):
        files.extend(_collect_files(root, rel_dir, ".class"))
    files.sort(key=lambda item: item[0])
    return files


def _collect_jar_entries(root: Path) -> list[tuple[str, bytes]]:
    """Sorted ``(entry-name, bytes)`` pairs from the built compiler/RTS jars."""
    entries: list[tuple[str, bytes]] = []
    for rel_jar in (BUILD_COMPILER_JAR, BUILD_RTS_JAR):
        jar_path = root / rel_jar
        if not jar_path.is_file():
            continue
        prefix = rel_jar.as_posix()
        try:
            with zipfile.ZipFile(jar_path) as jar:
                for info in jar.infolist():
                    if info.is_dir():
                        continue
                    # Namespace by jar so identical class names cannot collide.
                    entries.append(
                        (f"{prefix}!{info.filename}", jar.read(info.filename))
                    )
        except zipfile.BadZipFile as exc:
            raise StampError(f"corrupt jar {jar_path}: {exc}")
        except OSError as exc:
            raise StampError(f"cannot read jar {jar_path}: {exc}")
    entries.sort(key=lambda item: item[0])
    return entries


def compute_digests(root: Path) -> dict[str, str]:
    """Compute ``{source_sha_key: hex, bytecode_sha_key: hex}`` for ``root``."""
    sources = collect_java_sources(root)
    if not sources:
        missing = ", ".join(d.as_posix() for d in SOURCE_DIRS)
        raise StampError(
            f"no .java sources under {root} (looked for {missing})"
        )
    source_sha = digest_entries(sources)
    bytecode_entries = _collect_class_files(root) or _collect_jar_entries(root)
    if bytecode_entries:
        bytecode_sha = digest_entries(bytecode_entries)
    else:
        # No compiled output yet (pre-javac): the source digest doubles as
        # the bytecode digest so staleness stays checkable either way.
        bytecode_sha = source_sha
    return {SOURCE_SHA_KEY: source_sha, BYTECODE_SHA_KEY: bytecode_sha}


_HEX_DIGITS = frozenset("0123456789abcdefABCDEF")


def parse_recorded_stamps(text: str) -> dict[str, str | None]:
    """Extract recorded stamp digests (``None`` when a key is absent)."""
    recorded: dict[str, str | None] = {key: None for key in STAMP_KEYS}
    for line in text.splitlines():
        # Single pass: one tuple-startswith per key; a line can match at
        # most one key (keys share no prefix relation), so stop at first hit.
        for key in STAMP_KEYS:
            if line.startswith((key + ":", key + "=")):
                value = line[len(key) + 1:].strip()
                if len(value) == 64 and all(c in _HEX_DIGITS for c in value):
                    recorded[key] = value.lower()
                break
    return recorded


def stamp_evidence_text(text: str, digests: dict[str, str]) -> str:
    """Return ``text`` with both stamp lines refreshed (idempotent).

    Existing lines are preserved byte-for-byte and in order; present
    stamp lines are replaced in place, absent ones appended. The result
    always ends with exactly one newline.
    """
    lines = text.splitlines()
    seen: set[str] = set()
    for index, line in enumerate(lines):
        # Single pass per line: one tuple-startswith per key, first hit wins
        # (keys share no prefix relation, so at most one key can match).
        for key in STAMP_KEYS:
            if line.startswith((key + ":", key + "=")):
                lines[index] = f"{key}: {digests[key]}"
                seen.add(key)
                break
    for key in STAMP_KEYS:
        if key not in seen:
            lines.append(f"{key}: {digests[key]}")
    return "\n".join(lines) + "\n"


def read_closure_stamps(closure_dir: Path) -> dict[str, str | None]:
    """Read recorded stamps from the closure stamp file (``None`` if absent)."""
    stamp_file = closure_dir / CLOSURE_FILENAME
    try:
        text = stamp_file.read_text(encoding="utf-8")
    except (OSError, UnicodeDecodeError):
        return {key: None for key in STAMP_KEYS}
    return parse_recorded_stamps(text)


def stamp(
    evidence_path: Path, root: Path, closure_dir: Path | None = None
) -> dict[str, str]:
    """Stamp ``evidence_path`` (and the closure dir) with current digests."""
    if not evidence_path.is_file():
        raise StampError(f"evidence file not found: {evidence_path}")
    digests = compute_digests(root)
    try:
        text = evidence_path.read_text(encoding="utf-8")
    except (OSError, UnicodeDecodeError) as exc:
        raise StampError(f"cannot read evidence {evidence_path}: {exc}")
    updated = stamp_evidence_text(text, digests)
    if updated != text:
        try:
            evidence_path.write_text(updated, encoding="utf-8")
        except OSError as exc:
            raise StampError(f"cannot write evidence {evidence_path}: {exc}")
    if closure_dir is not None:
        if not closure_dir.is_dir():
            print(
                f"boot_archive_stamp: closure dir missing, "
                f"skipping {CLOSURE_FILENAME}: {closure_dir}",
                file=sys.stderr,
            )
        else:
            stamp_file = closure_dir / CLOSURE_FILENAME
            payload = "".join(f"{key}: {digests[key]}\n" for key in STAMP_KEYS)
            try:
                current = (
                    stamp_file.read_text(encoding="utf-8")
                    if stamp_file.is_file()
                    else None
                )
            except (OSError, UnicodeDecodeError) as exc:
                raise StampError(f"cannot read closure stamp {stamp_file}: {exc}")
            if current != payload:
                try:
                    stamp_file.write_text(payload, encoding="utf-8")
                except OSError as exc:
                    raise StampError(
                        f"cannot write closure stamp {stamp_file}: {exc}"
                    )
    return digests


def check(
    evidence_path: Path, root: Path, closure_dir: Path | None = None
) -> dict[str, object]:
    """Compare recorded stamps against current digests.

    Evidence problems (missing/unreadable/unstamped/stale) are reported
    as ``unstamped``/``stale`` dicts. Raises ``StampError`` only when the
    current digests themselves are uncomputable (no sources, corrupt
    jars); ``main()`` maps that to an ``error`` report, exit 2.
    """
    current = compute_digests(root)
    if not evidence_path.is_file():
        return {
            "status": STATUS_UNSTAMPED,
            "evidence": str(evidence_path),
            "recorded": {key: None for key in STAMP_KEYS},
            "current": current,
            "diagnostic": f"evidence file not found: {evidence_path}",
        }
    try:
        evidence_text = evidence_path.read_text(encoding="utf-8")
    except (OSError, UnicodeDecodeError) as exc:
        return {
            "status": STATUS_UNSTAMPED,
            "evidence": str(evidence_path),
            "recorded": {key: None for key in STAMP_KEYS},
            "current": current,
            "diagnostic": f"evidence unreadable {evidence_path}: {exc}",
        }
    recorded = parse_recorded_stamps(evidence_text)
    if any(recorded[key] is None for key in STAMP_KEYS):
        missing = ", ".join(key for key in STAMP_KEYS if recorded[key] is None)
        return {
            "status": STATUS_UNSTAMPED,
            "evidence": str(evidence_path),
            "recorded": recorded,
            "current": current,
            "diagnostic": f"evidence has no {missing} stamp: {evidence_path}",
        }
    if any(recorded[key] != current[key] for key in STAMP_KEYS):
        mismatched = ", ".join(
            f"{key} (recorded {recorded[key]}, current {current[key]})"
            for key in STAMP_KEYS
            if recorded[key] != current[key]
        )
        return {
            "status": STATUS_STALE,
            "evidence": str(evidence_path),
            "recorded": recorded,
            "current": current,
            "diagnostic": f"compiler+RTS changed since stamping: {mismatched}",
        }
    if closure_dir is not None and closure_dir.is_dir():
        closure_recorded = read_closure_stamps(closure_dir)
        if any(closure_recorded[key] != current[key] for key in STAMP_KEYS):
            return {
                "status": STATUS_STALE,
                "evidence": str(evidence_path),
                "recorded": recorded,
                "current": current,
                "closure": str(closure_dir / CLOSURE_FILENAME),
                "closure_recorded": closure_recorded,
                "diagnostic": (
                    f"closure stamp {closure_dir / CLOSURE_FILENAME} "
                    f"is missing or older than {evidence_path}; "
                    f"re-run stamp --closure-dir {closure_dir}"
                ),
            }
    return {
        "status": STATUS_FRESH,
        "evidence": str(evidence_path),
        "recorded": recorded,
        "current": current,
        "diagnostic": (
            f"compiler+RTS digests match {evidence_path}: "
            f"{current[BYTECODE_SHA_KEY]}"
        ),
    }


def _add_root_argument(parser: argparse.ArgumentParser) -> None:
    parser.add_argument(
        "--root",
        type=Path,
        default=default_root(),
        help="repository root holding jvm/compiler/src and jvm/rts/src",
    )


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        description="Stamp and verify boot-archive compiler+RTS digests."
    )
    sub = parser.add_subparsers(dest="command", required=True)

    compute = sub.add_parser("compute", help="print current digests as JSON")
    _add_root_argument(compute)

    stamp_cmd = sub.add_parser(
        "stamp", help="stamp evidence (and closure dir) with current digests"
    )
    stamp_cmd.add_argument("--evidence", type=Path, required=True)
    stamp_cmd.add_argument("--closure-dir", type=Path, default=None)
    _add_root_argument(stamp_cmd)

    check_cmd = sub.add_parser(
        "check", help="verify recorded stamps against current digests"
    )
    check_cmd.add_argument("--evidence", type=Path, required=True)
    check_cmd.add_argument("--closure-dir", type=Path, default=None)
    check_cmd.add_argument(
        "--warn-only",
        action="store_true",
        help="exit 0 even when stale or unstamped",
    )
    _add_root_argument(check_cmd)
    return parser


def main(argv: list[str] | None = None) -> int:
    parser = build_parser()
    args = parser.parse_args(argv)
    try:
        if args.command == "compute":
            print(json.dumps(compute_digests(args.root), indent=2, sort_keys=True))
            return 0
        if args.command == "stamp":
            digests = stamp(args.evidence, args.root, args.closure_dir)
            print(
                json.dumps(
                    {
                        "status": "stamped",
                        "evidence": str(args.evidence),
                        **digests,
                    },
                    indent=2,
                    sort_keys=True,
                )
            )
            return 0
        if args.command == "check":
            report = check(args.evidence, args.root, args.closure_dir)
            print(json.dumps(report, indent=2, sort_keys=True))
            if report["status"] == STATUS_FRESH:
                return 0
            if getattr(args, "warn_only", False):
                return 0
            return 2
    except StampError as exc:
        print(json.dumps({"status": "error", "diagnostic": str(exc)}, indent=2))
        print(f"boot_archive_stamp: error: {exc}", file=sys.stderr)
        return 2
    raise AssertionError(f"unknown command: {args.command}")


if __name__ == "__main__":
    raise SystemExit(main())
