#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Deterministic compiler+RTS digest stamping for `boot-archive.jar`.

Computes two deterministic SHA-256 digests over the compiler and the
runtime (`jvm/rts/src/`), in one of two toolchain modes:

- Legacy split mode (while ``jvm/compiler/src/**/*.java`` exists):
  over the sorted relative paths plus contents of every
  ``jvm/compiler/src/**/*.java`` and ``jvm/rts/src/**/*.java`` file.
- Unified mode (whenever any unified compiler source is present,
  even if the legacy ``jvm/compiler/src`` tree also still exists --
  a legacy secondary tree must never make unified sources be
  ignored): over ``*.hs``/``*.cabal`` under every unified root
  ``pixel_remote_bootstrap.sh``'s ``compute_boot_epoch`` hashes
  (``native-hs/{driver,codegen,ghcd,mstg,jstg,clr,llvm,wasmgc,declscc}``;
  missing sparse trees contribute nothing) plus
  ``jvm/rts/src/**/*.java`` and ``jvm/validator/src/**/*.java``,
  framed with a ``unified-toolchain-v3`` sentinel entry that also
  carries the ``ghc-jvm-link/3`` cache epoch (INV-COMP-008). The
  sentinel (and the disjoint source set) domain-separates unified
  digests from every legacy digest, so a stamp recorded by the old
  split pipeline -- or by the narrower pre-v2 unified coverage, or
  under the retired ``ghc-jvm-link`` v2 epoch -- can never validate
  as fresh against a unified tree, and vice versa. A tree with only
  one half of either mode (e.g. RTS sources
  alone, or unified ``.cabal`` files with no ``.hs``) fails closed
  instead of silently stamping a partial digest. Pure legacy trees
  (legacy sources, no unified sources) keep historical digests
  byte-for-byte.

The bytecode digest binds every consumed bytecode artifact
actually present: compiled ``.class`` entries under
``.build/jvm/compiler`` and ``.build/jvm/rts`` in legacy mode, and
only the RTS entries in unified mode (stale split-compiler classes
or ``ghc-jvm-compiler.jar`` caches are not part of the unified
toolchain and never enter its digest), plus the ``.class`` entries
of the shipped ``ghc-jvm-compiler.jar`` / ``ghc-jvm-rts.jar``
whenever present. Loose classes and shipped-jar entries are both
fingerprinted (by entry bytes, not archive-container metadata),
so drift -- changed bytes, appearance, or removal -- in either
form invalidates a recorded stamp, and a corrupt shipped jar
fails closed even when loose classes exist. Only when neither
form exists does the source digest double as the bytecode digest
so staleness stays checkable pre-``javac``. In unified mode the compiled stage-1
executables ``.build/goal0037/stage1/{ghc,ghcd}`` (fixed
repo-relative paths, no ambient environment) join the bytecode
digest whenever present, so a rebuilt/stale active exe invalidates
even when sources are unchanged; absence contributes nothing.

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

LEGACY_COMPILER_SOURCE_DIR = Path("jvm/compiler/src")
RTS_SOURCE_DIR = Path("jvm/rts/src")
VALIDATOR_SOURCE_DIR = Path("jvm/validator/src")
UNIFIED_COMPILER_SOURCE_DIR = Path("native-hs/mstg")
# Unified compiler roots, exactly as in pixel_remote_bootstrap.sh
# compute_boot_epoch (hs-source-dirs of exe:ghc plus driver/ghcd).
UNIFIED_COMPILER_SOURCE_DIRS = (
    Path("native-hs/driver"), Path("native-hs/codegen"),
    Path("native-hs/ghcd"), Path("native-hs/mstg"),
    Path("native-hs/jstg"), Path("native-hs/clr"),
    Path("native-hs/llvm"), Path("native-hs/wasmgc"),
    Path("native-hs/declscc"),
)
SOURCE_DIRS = (LEGACY_COMPILER_SOURCE_DIR, RTS_SOURCE_DIR)
# INV-COMP-008 cache epoch: the ghc-jvm-link format version every
# stamp/manifest under the unified toolchain is bound to. Bump here
# (in the existing sentinel, hence in both existing stamp keys)
# whenever the link schema changes; never add a parallel stamp file.
LINK_FORMAT = "ghc-jvm-link"
LINK_SCHEMA_VERSION = 3
# Domain-separation sentinel for unified-mode digests: legacy entries are
# always ``jvm/...`` ``.java`` paths, so this relpath can never collide
# with (or be produced by) a legacy digest. v3 (never v1/v2) so stamps
# recorded under the former mstg-only coverage, the wider v2 coverage,
# or the retired ghc-jvm-link v2 epoch cannot validate fresh; the
# ghc-jvm-link/3 token makes that epoch explicit in every digest.
UNIFIED_SENTINEL = (
    "unified-toolchain-v3:ghc-jvm-link/3:native-hs/*+jvm/rts/src+jvm/validator/src",
    b"unified-toolchain-v3:ghc-jvm-link/3\n",
)
BUILD_COMPILER_DIR = Path(".build/jvm/compiler")
BUILD_RTS_DIR = Path(".build/jvm/rts")
BUILD_COMPILER_JAR = Path(".build/jvm/ghc-jvm-compiler.jar")
BUILD_RTS_JAR = Path(".build/jvm/ghc-jvm-rts.jar")
# Compiled stage-1 executables (mk/goal0037-stage12.mk STAGE1_GHC_BIN /
# STAGE1_BIN under .build/goal0037); fixed paths, no environment lookup.
STAGE1_EXE_PATHS = (
    Path(".build/goal0037/stage1/ghc"),
    Path(".build/goal0037/stage1/ghcd"),
)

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


def _collect_unified_sources(root: Path) -> tuple[list[tuple[str, bytes]], bool]:
    """(entries, has_hs) over unified roots: *.hs/*.cabal, missing = []."""
    entries: list[tuple[str, bytes]] = []
    has_hs = False
    for rel_dir in UNIFIED_COMPILER_SOURCE_DIRS:
        hs = _collect_files(root, rel_dir, ".hs")
        has_hs = has_hs or bool(hs)
        entries.extend(hs)
        entries.extend(_collect_files(root, rel_dir, ".cabal"))
    return entries, has_hs


def _collect_stage1_exes(root: Path) -> list[tuple[str, bytes]]:
    """Stage-1 exe entries actually present at the fixed canonical paths."""
    entries: list[tuple[str, bytes]] = []
    for rel in STAGE1_EXE_PATHS:
        path = root / rel
        if not path.is_file():
            continue
        try:
            entries.append((rel.as_posix(), path.read_bytes()))
        except OSError as exc:
            raise StampError(f"cannot read stage1 exe {path}: {exc}")
    return entries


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


def _collect_class_files(
    root: Path, include_compiler: bool = True
) -> list[tuple[str, bytes]]:
    """Sorted ``.class`` entries under ``.build/jvm/{compiler,rts}``.

    With ``include_compiler=False`` (unified mode) only the RTS build
    dir is read; stale split-compiler classes never enter the digest.
    """
    files: list[tuple[str, bytes]] = []
    rel_dirs = (BUILD_RTS_DIR,) if not include_compiler else (
        BUILD_COMPILER_DIR, BUILD_RTS_DIR)
    for rel_dir in rel_dirs:
        files.extend(_collect_files(root, rel_dir, ".class"))
    files.sort(key=lambda item: item[0])
    return files


def _collect_jar_entries(
    root: Path, include_compiler: bool = True
) -> list[tuple[str, bytes]]:
    """Sorted ``(entry-name, bytes)`` pairs from the built compiler/RTS jars.

    With ``include_compiler=False`` (unified mode) only the RTS jar is
    read; a stale ``ghc-jvm-compiler.jar`` cache is ignored.
    """
    entries: list[tuple[str, bytes]] = []
    rel_jars = (BUILD_RTS_JAR,) if not include_compiler else (
        BUILD_COMPILER_JAR, BUILD_RTS_JAR)
    for rel_jar in rel_jars:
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
    """Compute ``{source_sha_key: hex, bytecode_sha_key: hex}`` for ``root``.

    Pure legacy mode (split ``jvm/compiler/src`` present with
    ``.java`` sources, plus ``jvm/rts/src``, and no unified ``.hs``)
    keeps the historical digests byte-for-byte. Unified mode
    (any unified ``.hs`` under the compute_boot_epoch roots, plus
    ``jvm/rts/src``) wins even when the legacy tree is also present,
    so a legacy secondary tree can never hide unified changes; it
    uses v3-sentinel-framed digests (carrying the ghc-jvm-link/3
    epoch) over the disjoint source set.
    Any other shape -- in particular RTS sources alone, which
    previously stamped a silent RTS-only digest -- fails closed.
    """
    legacy = _collect_files(root, LEGACY_COMPILER_SOURCE_DIR, ".java")
    rts = _collect_files(root, RTS_SOURCE_DIR, ".java")
    compiler, has_hs = _collect_unified_sources(root)
    unified = has_hs
    if unified and rts:
        validator = _collect_files(root, VALIDATOR_SOURCE_DIR, ".java")
        sources = compiler + rts + validator + [UNIFIED_SENTINEL]
        sources.sort(key=lambda item: item[0])
    elif legacy and rts and not unified:
        # Pure legacy only: not reachable with unified .hs present.
        sources = legacy + rts
        sources.sort(key=lambda item: item[0])
    elif rts:
        raise StampError(
            f"refusing partial toolchain stamp under {root}: "
            f"jvm/rts/src has .java sources but neither the legacy "
            f"split compiler ({LEGACY_COMPILER_SOURCE_DIR.as_posix()}/**/*.java) "
            f"nor the unified compiler "
            f"({', '.join(d.as_posix() for d in UNIFIED_COMPILER_SOURCE_DIRS)}/**/*.hs) is present"
        )
    else:
        looked = ", ".join(
            d.as_posix() for d in SOURCE_DIRS + UNIFIED_COMPILER_SOURCE_DIRS
        )
        raise StampError(
            f"no complete compiler+RTS sources under {root} "
            f"(looked for {looked})"
        )
    source_sha = digest_entries(sources)
    # Bind both consumed forms whenever present (never loose-or-jar):
    # a changed/appearing/removed shipped jar invalidates the stamp
    # even with loose classes present, and vice versa. Collecting the
    # jars unconditionally also keeps archive validation fail-closed
    # (corrupt jar -> StampError) alongside loose classes.
    bytecode_entries = (
        _collect_class_files(root, include_compiler=not unified)
        + _collect_jar_entries(root, include_compiler=not unified)
    )
    if unified:
        bytecode_entries = bytecode_entries + _collect_stage1_exes(root)
    if bytecode_entries:
        if unified:
            bytecode_entries = bytecode_entries + [UNIFIED_SENTINEL]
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
        help="repository root holding the compiler sources "
        "(legacy jvm/compiler/src or unified native-hs/*) and jvm/rts/src",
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
