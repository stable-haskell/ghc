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
  plus the production boot recipe actually present
  (``scripts/production_boot_docs.sh``,
  ``scripts/production_boot_modules.txt``) and the
  testsuite-closure builder (``scripts/build_testsuite_closure.py``,
  producer of the stamped ``testsuite-closure`` cache) -- absent
  recipe files (sparse fixtures) contribute nothing, so their
  digests are unchanged; legacy mode never includes them --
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
- ``verify-receipt --receipt <path>`` exits ``0`` only when one
  discovered boot receipt's full binding chain rechecks against the
  live digests and the exact sibling artifact (see
  ``verify_boot_receipt``); unknown, unparseable, or merely 64-hex
  receipts are ``"stale"`` with exit ``2``.

Only the standard library is used: stamping and checking never need a
JVM, a network, or a built tree.
"""
from __future__ import annotations

import argparse
import hashlib
import json
import re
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
# Production boot recipe (.1): the docs generator and its tracked
# 207-module inventory decide what the boot archive contains, and
# build_testsuite_closure.py produces the testsuite-closure cache
# this stamp guards (its ghc-internal recipe is the one
# production_boot_docs.sh mirrors). Unified mode only, present-only:
# absent files (sparse fixtures) contribute nothing and keep the
# historical digest; legacy mode ignores them entirely.
BOOT_RECIPE_FILES = (
    Path("scripts/production_boot_docs.sh"),
    Path("scripts/production_boot_modules.txt"),
    Path("scripts/build_testsuite_closure.py"),
)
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


def _collect_recipe_files(root: Path) -> list[tuple[str, bytes]]:
    """Present-only ``BOOT_RECIPE_FILES`` entries (absent = no entry).

    A recipe path that exists but is not a regular file fails closed
    instead of silently dropping out of the fingerprint.
    """
    entries: list[tuple[str, bytes]] = []
    for rel in BOOT_RECIPE_FILES:
        path = root / rel
        if not path.exists():
            continue
        if not path.is_file():
            raise StampError(f"boot recipe path {path} is not a regular file")
        try:
            entries.append((rel.as_posix(), path.read_bytes()))
        except OSError as exc:
            raise StampError(f"cannot read boot recipe {path}: {exc}")
    return entries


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
    epoch) over the disjoint source set, plus any present boot
    recipe files (``BOOT_RECIPE_FILES``; absent = historical digest).
    Any other shape -- in particular RTS sources alone, which
    previously stamped a silent RTS-only digest -- fails closed.
    """
    legacy = _collect_files(root, LEGACY_COMPILER_SOURCE_DIR, ".java")
    rts = _collect_files(root, RTS_SOURCE_DIR, ".java")
    compiler, has_hs = _collect_unified_sources(root)
    unified = has_hs
    if unified and rts:
        validator = _collect_files(root, VALIDATOR_SOURCE_DIR, ".java")
        # Recipe drift invalidates via the source key (check requires
        # both keys; pre-javac the bytecode key doubles the source key).
        recipe = _collect_recipe_files(root)
        sources = compiler + rts + validator + recipe + [UNIFIED_SENTINEL]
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
    """Extract recorded stamp digests (``None`` when a key is absent).

    A key stamped more than once with conflicting values is ambiguous
    evidence and parses as absent (``None``): last-line-wins would let
    a fresh trailing stamp hide a stale earlier one (INV-COMP-008).
    Identical duplicates stay valid, so :func:`stamp_evidence_text`
    (which rewrites every occurrence to the live digest) can repair
    them.  A malformed line conflicts with any valid duplicate.
    """
    recorded: dict[str, str | None] = {key: None for key in STAMP_KEYS}
    poisoned: set[str] = set()
    seen: set[str] = set()
    for line in text.splitlines():
        # Single pass: one tuple-startswith per key; a line can match at
        # most one key (keys share no prefix relation), so stop at first hit.
        for key in STAMP_KEYS:
            if line.startswith((key + ":", key + "=")):
                if key in poisoned:
                    break
                value = line[len(key) + 1:].strip()
                parsed = (
                    value.lower()
                    if len(value) == 64 and all(c in _HEX_DIGITS for c in value)
                    else None
                )
                if key in seen and parsed != recorded[key]:
                    recorded[key] = None
                    poisoned.add(key)
                elif parsed is not None:
                    recorded[key] = parsed
                seen.add(key)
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
    if closure_dir is not None and not closure_dir.is_dir():
        # An explicitly requested closure dir that is absent can never
        # vouch for the evidence stamp: stale, never silently fresh.
        return {
            "status": STATUS_STALE,
            "evidence": str(evidence_path),
            "recorded": recorded,
            "current": current,
            "closure": str(closure_dir / CLOSURE_FILENAME),
            "closure_recorded": {key: None for key in STAMP_KEYS},
            "diagnostic": (
                f"closure dir {closure_dir} does not exist; "
                f"stamping/evidence alone cannot validate the closure"
            ),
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


PRODUCER_RECEIPT_NAMES = (
    "boot-archive-producer-receipt.sha256",
    "production-boot-producer-receipt.sha256",
)
LEGACY_PRODUCER_RECEIPT = "boot-archive-producer-receipt.sha256"
BOOT_EPOCH_NAME = ".boot-epoch.sha256"
BOOT_ARCHIVE_MANIFEST_NAME = "boot-archive-manifest.json"
BOOT_NATIVE_RECEIPT_NAME = "boot-native-receipt.json"
BOOT_NATIVE_RECEIPT_SHA_NAME = "boot-native-receipt.json.sha256"
BOOT_NATIVE_VALIDATOR_ID = (
    "validateBootTexts:FullValidation:barrier-order:Uncovered-fail-closed"
)
BOOT_NATIVE_RECEIPT_KEYS = frozenset({
    "manifest", "cap", "validator", "tool", "profile", "schema_sha256",
    "index_sha256", "frontend_sha256", "schema_text", "dependencies",
    "docs",
})
DEMO_RECEIPT_KEYS = frozenset({
    "schema", "index_sha256", "profile", "frontend", "docs", "validator",
    "interpreter", "jsonschema",
})
RELOCATABLE_RECEIPT_KEYS = frozenset({
    "dbroot", "docs", "index_sha256", "schema", "target", "version",
})
PROFILE_KEYS = (
    "ghc_version", "ghc_src", "frontend", "frontend_sha256", "jstg_abi",
)
# Pinned validator-owned files of the demo receipt producer
# (demo_bootlib_index VALIDATOR_MODULES + SCHEMA_REL), resolved under
# the caller-trusted root -- never paths taken from receipt JSON keys.
DEMO_VALIDATOR_FILES = frozenset({
    "jstg2/__init__.py", "jstg2/__main__.py", "jstg2/validate.py",
    "jstg2/canonical.py", "jstg2/header.py", "jstg2/finding.py",
    "schemas/jstg-v2.schema.json",
})
_LOWER_HEX = frozenset("0123456789abcdef")


def _sha256_file(path: Path) -> str:
    digest = hashlib.sha256()
    with path.open("rb") as handle:
        for chunk in iter(lambda: handle.read(65536), b""):
            digest.update(chunk)
    return digest.hexdigest()


def _is_lower_hex64(value: object) -> bool:
    return (
        isinstance(value, str)
        and len(value) == 64
        and all(char in _LOWER_HEX for char in value)
    )


def _receipt_token(path: Path) -> str | None:
    """Single lowercase 64-hex token in ``path`` (whitespace ignored)."""
    try:
        token = path.read_bytes().decode("ascii").strip()
    except (OSError, UnicodeDecodeError):
        return None
    if any(char.isspace() for char in token):
        return None
    return token if _is_lower_hex64(token) else None


def _evidence_field(text: str, key: str) -> list[str]:
    return re.findall(
        rf"^{re.escape(key)}[:=][ \t]*(\S+)[ \t]*$", text, re.MULTILINE
    )


def _verify_evidence_pair(
    directory: Path, live: dict[str, str]
) -> tuple[str | None, str | None]:
    """Bind sibling evidence+jar to both live digests and exact bytes.

    Returns ``(archive_sha256, None)`` on success, else ``(None, why)``.
    """
    evidence = directory / "producer-evidence.txt"
    jar = directory / "boot-archive.jar"
    if not evidence.is_file() or not jar.is_file():
        return None, (
            f"missing producer-evidence.txt/boot-archive.jar pair under "
            f"{directory}; cannot bind exact artifact"
        )
    try:
        text = evidence.read_text(encoding="utf-8")
    except (OSError, UnicodeDecodeError) as exc:
        return None, f"producer evidence unreadable {evidence}: {exc}"
    recorded = parse_recorded_stamps(text)
    if any(recorded[key] is None for key in STAMP_KEYS):
        return None, f"producer evidence lacks both stamp digests: {evidence}"
    mismatched = [
        key for key in STAMP_KEYS if recorded[key] != live[key]
    ]
    if mismatched:
        return None, (
            "producer evidence stamp(s) stale vs live toolchain: "
            + ", ".join(mismatched)
        )
    archive_values = _evidence_field(text, "archive_sha256")
    if len(archive_values) != 1 or not _is_lower_hex64(archive_values[0]):
        return None, "producer evidence must carry exactly one archive_sha256"
    size_values = _evidence_field(text, "output_bytes")
    if len(size_values) != 1 or not size_values[0].isdigit():
        return None, "producer evidence must carry exactly one output_bytes"
    if archive_values[0] != _sha256_file(jar):
        return None, f"boot-archive.jar bytes do not match archive_sha256 in {evidence}"
    if int(size_values[0]) != jar.stat().st_size:
        return None, f"boot-archive.jar size does not match output_bytes in {evidence}"
    return archive_values[0], None


def _verify_emitted_manifest(
    directory: Path, archive_sha: str, receipt_token: str
) -> str | None:
    """Bind a present legacy emitted manifest to archive and receipt."""
    path = directory / BOOT_ARCHIVE_MANIFEST_NAME
    try:
        doc = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, UnicodeDecodeError, ValueError) as exc:
        return f"emitted manifest unparseable {path}: {exc}"
    if not isinstance(doc, dict) or doc.get("manifest") != "boot-archive-manifest/2":
        return f"emitted manifest {path} is not boot-archive-manifest/2"
    archive = doc.get("archive")
    if not isinstance(archive, dict) or archive.get("sha256") != archive_sha:
        return f"emitted manifest {path} archive_sha256 does not bind boot-archive.jar"
    if doc.get("producer_receipt_sha256") != receipt_token:
        return f"emitted manifest {path} producer_receipt_sha256 does not bind the receipt"
    return None


def _is_sha_row(row: object) -> bool:
    return (
        isinstance(row, dict)
        and set(row.keys()) == {"path", "sha256"}
        and isinstance(row["path"], str)
        and _is_lower_hex64(row["sha256"])
    )


def _verify_live_rows(base: Path, rows: list, label: str) -> str | None:
    """Rehash every referenced doc under ``base``; missing/drifted is stale.

    Row paths come from untrusted JSON: only non-empty relative,
    non-escaping paths under the receipt's own directory are ever
    opened -- never an absolute or ``..`` path, never a bare
    JSON-supplied path resolved against the caller cwd.
    """
    for row in rows:
        rel = row["path"]
        if (
            not rel or "\x00" in rel or "\\" in rel
            or Path(rel).is_absolute() or ".." in Path(rel).parts
        ):
            return f"{label} path is empty, absolute, or escaping: {rel!r}"
        cand = base / rel
        try:
            cand.resolve().relative_to(base.resolve())
        except (OSError, ValueError):
            return f"{label} path escapes {base} through a symlink: {rel!r}"
        if not cand.is_file():
            return f"{label} {rel} is missing under {base}; cannot recheck bytes"
        if _sha256_file(cand) != row["sha256"]:
            return f"{label} {rel} bytes do not match its recorded sha256"
    return None


def _verify_sibling_evidence(directory: Path, live: dict[str, str]) -> str | None:
    """Bind a JSON receipt to both live digests via its evidence pair.

    JSON receipts carry no toolchain digest of their own, so freshness
    is only establishable beside the producer evidence pair (in the
    receipt directory or its ``boot-archive`` child) stamping both
    live digests over the exact sibling jar. Absent pair is stale.
    """
    for cand_dir in (directory, directory / "boot-archive"):
        if (cand_dir / "producer-evidence.txt").is_file() and (
            cand_dir / "boot-archive.jar"
        ).is_file():
            _, why = _verify_evidence_pair(cand_dir, live)
            return why
    return (
        f"no producer-evidence.txt/boot-archive.jar pair under {directory} "
        "binding both live toolchain digests; unverifiable"
    )


def _verify_native_receipt(receipt: Path) -> str | None:
    """Strict shape + sibling .sha256 + referenced index recheck."""
    token = _receipt_token(receipt.parent / BOOT_NATIVE_RECEIPT_SHA_NAME)
    if token is None or token != _sha256_file(receipt):
        return "boot-native-receipt.json.sha256 does not bind the receipt bytes"
    try:
        doc = json.loads(receipt.read_text(encoding="utf-8"))
    except (OSError, UnicodeDecodeError, ValueError) as exc:
        return f"boot-native receipt unparseable {receipt}: {exc}"
    if not isinstance(doc, dict) or set(doc.keys()) != BOOT_NATIVE_RECEIPT_KEYS:
        return "boot-native receipt does not carry the exact receipt/1 keys"
    if doc["manifest"] != "boot-native-receipt/1":
        return "boot-native receipt manifest tag is not boot-native-receipt/1"
    cap = doc["cap"]
    if isinstance(cap, bool) or not isinstance(cap, int) or not 0 <= cap <= 16777216:
        return "boot-native receipt cap is outside 0..16777216"
    if doc["validator"] != BOOT_NATIVE_VALIDATOR_ID:
        return "boot-native receipt validator is not the pinned native validator"
    for key in ("tool", "profile", "schema_text"):
        if not isinstance(doc[key], str) or not doc[key]:
            return f"boot-native receipt {key} binding is empty or not a string"
    try:
        json.loads(doc["schema_text"])
    except ValueError:
        return "boot-native receipt schema_text is unparseable JSON"
    if hashlib.sha256(doc["schema_text"].encode("utf-8")).hexdigest() != doc["schema_sha256"]:
        return "boot-native receipt schema_sha256 does not bind its schema_text bytes"
    for key in ("schema_sha256", "index_sha256", "frontend_sha256"):
        if not _is_lower_hex64(doc[key]):
            return f"boot-native receipt {key} is not a lowercase SHA-256"
    deps = doc["dependencies"]
    if (
        not isinstance(deps, list) or not deps
        or not all(_is_lower_hex64(dep) for dep in deps)
        or len(set(deps)) != len(deps)
    ):
        return "boot-native receipt dependencies are empty, malformed, or duplicated"
    docs = doc["docs"]
    if not isinstance(docs, list) or not docs or not all(map(_is_sha_row, docs)):
        return "boot-native receipt docs are empty or malformed"
    paths = [row["path"] for row in docs]
    for rel in paths:
        parts = Path(rel).parts
        if not rel or Path(rel).is_absolute() or ".." in parts:
            return "boot-native receipt doc path is empty, absolute, or escaping"
    if len(set(paths)) != len(paths):
        return "boot-native receipt doc paths are duplicated"
    # Producer shape (mkBootNativeContext): ordered dependency snapshots
    # followed by the bound document digests in doc order. A receipt
    # whose dependencies do not carry the docs/frontend/index digests
    # cannot establish that ordered binding.
    if len(deps) <= len(docs) or deps[-len(docs):] != [row["sha256"] for row in docs]:
        return "boot-native receipt dependencies do not carry the ordered doc digests"
    if doc["frontend_sha256"] not in deps or doc["index_sha256"] not in deps:
        return "boot-native receipt dependencies omit the frontend/index snapshots"
    why = _verify_live_rows(receipt.parent, docs, "boot-native receipt doc")
    if why is not None:
        return why
    index = receipt.parent / "bootlib.index.json"
    if not index.is_file():
        return "boot-native receipt has no sibling bootlib.index.json to recheck"
    if doc["index_sha256"] != _sha256_file(index):
        return "boot-native receipt index_sha256 does not bind bootlib.index.json"
    try:
        index_doc = json.loads(index.read_text(encoding="utf-8"))
    except (OSError, UnicodeDecodeError, ValueError) as exc:
        return f"bootlib index unparseable {index}: {exc}"
    index_docs = index_doc.get("docs") if isinstance(index_doc, dict) else None
    if (
        not isinstance(index_docs, list) or not index_docs
        or not all(map(_is_sha_row, index_docs))
        or {r["path"]: r["sha256"] for r in index_docs}
        != {row["path"]: row["sha256"] for row in docs}
    ):
        return "boot-native receipt docs do not match bootlib.index.json docs"
    return None


def _verify_validation_receipt(receipt: Path, root: Path) -> str | None:
    """Known schema-1 shapes only, with live index/docs/validator recheck."""
    try:
        doc = json.loads(receipt.read_text(encoding="utf-8"))
    except (OSError, UnicodeDecodeError, ValueError) as exc:
        return f"validation receipt unparseable {receipt}: {exc}"
    if not isinstance(doc, dict):
        return "validation receipt is not a JSON object"
    keys = set(doc.keys())
    if keys not in (DEMO_RECEIPT_KEYS, RELOCATABLE_RECEIPT_KEYS):
        return "validation receipt shape is unknown (no committed producer emits it)"
    if doc["schema"] != 1 or isinstance(doc["schema"], bool):
        return "validation receipt schema is not 1"
    if not _is_lower_hex64(doc["index_sha256"]):
        return "validation receipt index_sha256 is not a lowercase SHA-256"
    index = receipt.parent / "bootlib.index.json"
    if not index.is_file():
        return "validation receipt has no sibling bootlib.index.json to recheck"
    if doc["index_sha256"] != _sha256_file(index):
        return "validation receipt index_sha256 does not bind bootlib.index.json"
    if keys == RELOCATABLE_RECEIPT_KEYS:
        if not isinstance(doc["docs"], int) or isinstance(doc["docs"], bool) or doc["docs"] <= 0:
            return "validation receipt docs count is not a positive integer"
        for key in ("dbroot", "target", "version"):
            if not isinstance(doc[key], str) or not doc[key]:
                return f"validation receipt {key} binding is empty"
        try:
            reloc_index = json.loads(index.read_text(encoding="utf-8"))
        except (OSError, UnicodeDecodeError, ValueError) as exc:
            return f"bootlib index unparseable {index}: {exc}"
        if not isinstance(reloc_index, dict) or reloc_index.get("schema") != 1:
            return "relocatable bootlib index is not schema 1"
        reloc_profile = reloc_index.get("profile")
        if not isinstance(reloc_profile, dict) or set(reloc_profile) != {"dbroot", "target", "version"}:
            return "relocatable bootlib index profile is malformed"
        for key in ("dbroot", "target", "version"):
            if reloc_profile.get(key) != doc[key]:
                return f"validation receipt {key} does not match bootlib.index.json"
        reloc_docs = reloc_index.get("docs")
        if not isinstance(reloc_docs, list) or not reloc_docs or not all(map(_is_sha_row, reloc_docs)):
            return "relocatable bootlib index docs are empty or malformed"
        if doc["docs"] != len(reloc_docs):
            return "validation receipt docs count does not match bootlib.index.json"
        return _verify_live_rows(receipt.parent, reloc_docs, "validation receipt doc")
    profile = doc["profile"]
    if not isinstance(profile, dict) or set(profile.keys()) != set(PROFILE_KEYS):
        return "validation receipt profile does not carry the exact profile keys"
    if not _is_lower_hex64(profile["frontend_sha256"]):
        return "validation receipt profile frontend_sha256 is malformed"
    try:
        index_doc = json.loads(index.read_text(encoding="utf-8"))
    except (OSError, UnicodeDecodeError, ValueError) as exc:
        return f"bootlib index unparseable {index}: {exc}"
    if not isinstance(index_doc, dict) or index_doc.get("schema") != 1:
        return "bootlib index is not a schema-1 object"
    if index_doc.get("profile") != profile:
        return "validation receipt profile does not match bootlib.index.json"
    docs = doc["docs"]
    if not isinstance(docs, list) or not docs or not all(map(_is_sha_row, docs)):
        return "validation receipt docs are empty or malformed"
    if index_doc.get("docs") != docs:
        return "validation receipt docs do not match bootlib.index.json"
    if len({row["path"] for row in docs}) != len(docs):
        return "validation receipt doc paths are duplicated"
    # Missing referenced docs are stale, never silently accepted; doc
    # paths are opened only under the receipt directory.
    why = _verify_live_rows(receipt.parent, docs, "validation receipt doc")
    if why is not None:
        return why
    frontend = doc["frontend"]
    if (
        not isinstance(frontend, dict) or set(frontend) != {"path", "sha256"}
        or not isinstance(frontend["path"], str) or not frontend["path"]
        or not _is_lower_hex64(frontend["sha256"])
        or frontend["path"] != profile["frontend"]
        or frontend["sha256"] != profile["frontend_sha256"]
    ):
        return "validation receipt frontend binding is malformed or differs from profile"
    validator = doc["validator"]
    files = validator.get("files") if isinstance(validator, dict) else None
    if (
        not isinstance(validator, dict) or set(validator) != {"files"}
        or not isinstance(files, dict) or set(files) != DEMO_VALIDATOR_FILES
        or not all(_is_lower_hex64(v) for v in files.values())
    ):
        return "validation receipt validator.files binding is malformed"
    # Live validator bytes under the trusted root, by pinned relative
    # names only; receipt JSON keys never choose filesystem paths.
    for rel in sorted(DEMO_VALIDATOR_FILES):
        cand = root / rel
        if not cand.is_file():
            return f"validation receipt validator file {rel} is missing under {root}"
        if _sha256_file(cand) != files[rel]:
            return f"validation receipt validator file {rel} bytes drifted"
    interp = doc["interpreter"]
    if (
        not isinstance(interp, dict) or set(interp) != {"executable", "version"}
        or not all(isinstance(interp[k], str) and interp[k] for k in interp)
    ):
        return "validation receipt interpreter binding is malformed"
    binding = doc["jsonschema"]
    closure = binding.get("closure") if isinstance(binding, dict) else None
    if (
        not isinstance(binding, dict)
        or set(binding) != {"version", "module", "closure", "uninstalled"}
        or not isinstance(binding["version"], str) or not binding["version"]
        or not isinstance(binding["module"], str) or not binding["module"]
        or not isinstance(closure, list)
        or not all(
            isinstance(e, dict) and set(e) == {"name", "version", "origin"}
            and all(isinstance(e[k], str) and e[k] for k in e)
            for e in closure
        )
        or not isinstance(binding["uninstalled"], list)
        or not all(isinstance(n, str) and n for n in binding["uninstalled"])
    ):
        return "validation receipt jsonschema binding is malformed"
    return None


def verify_boot_receipt(receipt_path: Path, root: Path) -> dict[str, object]:
    """Verify one discovered boot receipt against the live toolchain.

    Fresh only when the receipt's own binding chain rechecks: producer
    receipts hash the sibling producer-evidence manifest, which must
    stamp BOTH live digests and bind the exact sibling boot-archive.jar
    bytes/size (and the emitted legacy manifest when present/required);
    a boot epoch must equal the live source digest and be backed by
    that same evidence pair; native and validation receipts must carry
    their exact producer shapes, rehash every referenced doc (and, for
    demo receipts, every pinned validator file under ``root``) from
    trusted bases only, and be backed by that same live evidence pair.
    Unknown, unparseable, or merely 64-hex receipts are stale. Live
    digest computation failures raise ``StampError`` (fail closed).
    """
    live = compute_digests(root)
    name = receipt_path.name
    directory = receipt_path.parent

    def stale(diagnostic: str) -> dict[str, object]:
        return {
            "status": STATUS_STALE,
            "receipt": str(receipt_path),
            "current": live,
            "diagnostic": diagnostic,
        }

    if name in PRODUCER_RECEIPT_NAMES:
        token = _receipt_token(receipt_path)
        if token is None:
            return stale(f"{name} is not a single lowercase 64-hex token")
        evidence = directory / "producer-evidence.txt"
        if not evidence.is_file():
            return stale(f"{name} has no sibling producer-evidence.txt to bind")
        if token != _sha256_file(evidence):
            return stale(f"{name} does not hash producer-evidence.txt bytes")
        archive_sha, why = _verify_evidence_pair(directory, live)
        if why is not None:
            return stale(why)
        assert archive_sha is not None
        manifest = directory / BOOT_ARCHIVE_MANIFEST_NAME
        if name == LEGACY_PRODUCER_RECEIPT and not manifest.is_file():
            return stale(
                "legacy producer receipt lacks the emitted "
                f"{BOOT_ARCHIVE_MANIFEST_NAME} binding"
            )
        if manifest.is_file():
            why = _verify_emitted_manifest(directory, archive_sha, token)
            if why is not None:
                return stale(why)
    elif name == BOOT_EPOCH_NAME:
        token = _receipt_token(receipt_path)
        if token is None:
            return stale(f"{name} is not a single lowercase 64-hex token")
        if token != live[SOURCE_SHA_KEY]:
            return stale(f"{name} does not equal the live compiler_rts_source_sha256")
        why = _verify_sibling_evidence(directory, live)
        if why is not None:
            return stale(why)
    elif name == BOOT_NATIVE_RECEIPT_NAME:
        why = _verify_native_receipt(receipt_path)
        if why is not None:
            return stale(why)
        why = _verify_sibling_evidence(directory, live)
        if why is not None:
            return stale(why)
    elif name == "validation-receipt.json":
        why = _verify_validation_receipt(receipt_path, root)
        if why is not None:
            return stale(why)
        why = _verify_sibling_evidence(directory, live)
        if why is not None:
            return stale(why)
    else:
        return stale(f"unknown boot receipt kind '{name}'; cannot establish freshness")
    return {
        "status": STATUS_FRESH,
        "receipt": str(receipt_path),
        "current": live,
        "diagnostic": f"boot receipt binds live digests and exact artifact: {receipt_path}",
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

    verify_cmd = sub.add_parser(
        "verify-receipt",
        help="verify one discovered boot receipt against live digests",
    )
    verify_cmd.add_argument("--receipt", type=Path, required=True)
    _add_root_argument(verify_cmd)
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
        if args.command == "verify-receipt":
            report = verify_boot_receipt(args.receipt, args.root)
            print(json.dumps(report, indent=2, sort_keys=True))
            return 0 if report["status"] == STATUS_FRESH else 2
    except StampError as exc:
        print(json.dumps({"status": "error", "diagnostic": str(exc)}, indent=2))
        print(f"boot_archive_stamp: error: {exc}", file=sys.stderr)
        return 2
    raise AssertionError(f"unknown command: {args.command}")


if __name__ == "__main__":
    raise SystemExit(main())
