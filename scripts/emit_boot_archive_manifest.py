#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""emit_boot_archive_manifest: emit the installer-owned boot-archive-manifest.json.

BUILD-TIME ONLY script (same standing as scripts/emit_frontend_producer_seeds.py
and scripts/demo_bootlib_index.py): it runs at installer setup time to describe
a prebuilt boot-library archive. It is NEVER used by the production compiler
path and never reimplements assembly or semantic validation.

The emitted document mirrors the ``boot-archive-manifest/1`` schema parsed by
``parseBootArchiveManifest`` in native-hs/installed-resources/BootArchiveReuse.hs:
exact tag ``boot-archive-manifest/1`` in the ``manifest`` field and exactly the
``manifestKeys`` key set (``archive, classes, docs, feature_manifest_sha256,
frontend_sha256, index, licenses, manifest, producer, producer_receipt_sha256,
profile, toolchain, writer_version``). The ``executable_entry`` / ``main_class``
spellings are never emitted (there are no CLI flags for them).

Usage::

    python3 scripts/emit_boot_archive_manifest.py \\
        --index-index-json bootlib.index.json --archive bootlib.jar \\
        --archive-sha256 64HEX --index-sha256 64HEX \\
        --frontend-sha256 64HEX --ghc-version VER --jdk-profile PROF \\
        --writer-version VER --producer reference-java-bootstrap|native \\
        --producer-receipt-sha256 64HEX --feature-sha256 64HEX \\
        [--license name=sha ...] --profile-key key=value [...] --out manifest.json

Behavior: docs rows (``path`` + ``sha256``, index order preserved) are read from
the bootlib index JSON; archive classes are listed with ``zipfile`` (sorted
unique); exactly one non-class entry ``META-INF/MANIFEST.MF`` is tolerated;
licenses are sorted by name with unique names; profile is a string-pair object;
toolchain is ``{ghc_version, jdk_profile}``. Any malformed input, empty docs, or
inventory violation refuses loudly (exit 2, stderr) and writes nothing. Output
is deterministic (fixed key order, LF endings, atomic write).
"""

from __future__ import annotations

import argparse
import json
import os
import sys
import tempfile
import zipfile

SCHEMA_TAG = "boot-archive-manifest/1"

#: Exact key set from BootArchiveReuse.manifestKeys (alphabetical); the emit
#: order below follows this list so output bytes are deterministic.
MANIFEST_KEYS = [
    "archive",
    "classes",
    "docs",
    "feature_manifest_sha256",
    "frontend_sha256",
    "index",
    "licenses",
    "manifest",
    "producer",
    "producer_receipt_sha256",
    "profile",
    "toolchain",
    "writer_version",
]

MANIFEST_ENTRY = "META-INF/MANIFEST.MF"
PRODUCER_KINDS = ("reference-java-bootstrap", "native")
HEX_CHARS = frozenset("0123456789abcdef")


def refuse(message: str) -> None:
    print(f"emit_boot_archive_manifest: refusing: {message}", file=sys.stderr)
    raise SystemExit(2)


def check_sha(value: str, flag: str) -> str:
    if len(value) != 64 or any(c not in HEX_CHARS for c in value):
        refuse(f"{flag} must be exactly 64 lowercase hex digits (got {value!r})")
    return value


def check_token(value: str, flag: str) -> str:
    # Mirrors BootArchiveReuse.asToken: non-empty, no controls, no DEL.
    if not value or any(c < " " or c == "\x7f" for c in value):
        refuse(f"{flag} must be a non-empty single-line token (got {value!r})")
    return value


def check_path_text(value: str, flag: str) -> str:
    # Mirrors BootArchiveReuse.asPathText: non-empty, no NUL.
    if not value or "\0" in value:
        refuse(f"{flag} must be a non-empty NUL-free path (got {value!r})")
    return value


def valid_class_name(name: str) -> bool:
    """Mirror BootArchiveReuse.validClassName exactly."""
    if not name:
        return False
    if any(ord(c) > 127 for c in name):
        return False
    if not name.endswith(".class"):
        return False
    if "\\" in name:
        return False
    if name.startswith("/"):
        return False
    for segment in name.split("/"):
        if segment in ("", ".", ".."):
            return False
    return True


def parse_name_sha(pair: str, flag: str, value_kind: str) -> tuple[str, str]:
    if "=" not in pair:
        refuse(f"{flag} must be {value_kind} (got {pair!r})")
    name, _, sha = pair.partition("=")
    if not name or "\0" in name:
        refuse(f"{flag} name must be non-empty NUL-free (got {pair!r})")
    check_sha(sha, f"{flag} sha256")
    return name, sha


def read_doc_rows(index_json_path: str) -> list[tuple[str, str]]:
    try:
        with open(index_json_path, "r", encoding="utf-8") as handle:
            index = json.load(handle)
    except (OSError, ValueError) as exc:
        refuse(f"cannot read index JSON {index_json_path!r}: {exc}")
    if not isinstance(index, dict):
        refuse(f"index JSON {index_json_path!r} must be an object")
    docs = index.get("docs")
    if not isinstance(docs, list):
        refuse(f"index JSON {index_json_path!r} must carry a docs array")
    if not docs:
        refuse(f"index JSON {index_json_path!r} document list is empty")
    rows: list[tuple[str, str]] = []
    for entry in docs:
        if not isinstance(entry, dict) or set(entry.keys()) != {"path", "sha256"}:
            refuse(f"index docs[] row must hold exactly path+sha256 (got {entry!r})")
        path, sha = entry["path"], entry["sha256"]
        if not isinstance(path, str) or not path or "\0" in path:
            refuse(f"index docs[] row has a bad path (got {entry!r})")
        if not isinstance(sha, str) or len(sha) != 64 or any(
            c not in HEX_CHARS for c in sha
        ):
            refuse(f"index docs[] row has a bad sha256 (got {entry!r})")
        rows.append((path, sha))  # index order preserved
    return rows


def list_archive_classes(archive_path: str) -> list[str]:
    try:
        handle = zipfile.ZipFile(archive_path, "r")
    except (OSError, zipfile.BadZipFile) as exc:
        refuse(f"cannot read archive {archive_path!r}: {exc}")
    with handle:
        names = handle.namelist()
    if len(set(names)) != len(names):
        refuse(f"archive {archive_path!r} holds duplicate entry names")
    classes: list[str] = []
    seen_manifest = False
    for name in names:
        if name.endswith("/"):
            refuse(f"archive {archive_path!r} holds a directory entry {name!r}")
        if name == MANIFEST_ENTRY:
            if seen_manifest:
                refuse(f"archive {archive_path!r} holds a duplicate {MANIFEST_ENTRY!r}")
            seen_manifest = True
            continue
        if not valid_class_name(name):
            refuse(f"archive {archive_path!r} holds an unexpected entry {name!r}")
        classes.append(name)
    if not classes:
        refuse(f"archive {archive_path!r} class inventory is empty")
    if len(set(classes)) != len(classes):
        refuse(f"archive {archive_path!r} holds duplicate class names")
    return sorted(classes)


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--index-index-json", required=True)
    parser.add_argument("--archive", required=True)
    parser.add_argument("--archive-sha256", required=True)
    parser.add_argument("--index-sha256", required=True)
    parser.add_argument("--frontend-sha256", required=True)
    parser.add_argument("--ghc-version", required=True)
    parser.add_argument("--jdk-profile", required=True)
    parser.add_argument("--writer-version", required=True)
    parser.add_argument("--producer", required=True, choices=list(PRODUCER_KINDS))
    parser.add_argument("--producer-receipt-sha256", required=True)
    parser.add_argument("--feature-sha256", required=True)
    parser.add_argument("--license", dest="licenses", action="append", default=[])
    parser.add_argument("--profile-key", dest="profile_keys", action="append", default=[])
    parser.add_argument("--out", required=True)
    return parser


def main(argv: list[str] | None = None) -> int:
    args = build_parser().parse_args(argv)

    archive = check_path_text(args.archive, "--archive")
    index_json = check_path_text(args.index_index_json, "--index-index-json")
    archive_sha = check_sha(args.archive_sha256, "--archive-sha256")
    index_sha = check_sha(args.index_sha256, "--index-sha256")
    frontend_sha = check_sha(args.frontend_sha256, "--frontend-sha256")
    receipt_sha = check_sha(args.producer_receipt_sha256, "--producer-receipt-sha256")
    feature_sha = check_sha(args.feature_sha256, "--feature-sha256")
    ghc_version = check_token(args.ghc_version, "--ghc-version")
    jdk_profile = check_token(args.jdk_profile, "--jdk-profile")
    writer_version = check_token(args.writer_version, "--writer-version")
    if "\0" in args.out or not args.out:
        refuse(f"--out must name an output file (got {args.out!r})")

    docs = read_doc_rows(index_json)
    classes = list_archive_classes(archive)

    licenses: list[tuple[str, str]] = []
    for raw in args.licenses:
        name, sha = parse_name_sha(raw, "--license", "name=sha256")
        # Mirrors BootArchiveReuse.validLicenseName (Source113 tree
        # inventory): '/'-separated paths relative to the license
        # directory; basenames stay valid single-segment entries.
        segments = name.split("/")
        if (not name or "\\" in name or name.startswith("/")
                or any(seg in ("", ".", "..") for seg in segments)):
            refuse(f"--license name must be a relative path (got {raw!r})")
        licenses.append((name, sha))
    license_names = [name for name, _ in licenses]
    if len(set(license_names)) != len(license_names):
        refuse("license inventory holds duplicate names")
    licenses.sort(key=lambda row: row[0])

    profile: list[tuple[str, str]] = []
    for raw in args.profile_keys:
        if "=" not in raw:
            refuse(f"--profile-key must be key=value (got {raw!r})")
        key, _, value = raw.partition("=")
        if not key or "\0" in key:
            refuse(f"--profile-key key must be non-empty NUL-free (got {raw!r})")
        if "\0" in value:
            refuse(f"--profile-key value carries NUL (got {raw!r})")
        profile.append((key, value))
    if not profile:
        refuse("profile tuple is empty (at least one --profile-key is required)")
    profile_keys = [key for key, _ in profile]
    if len(set(profile_keys)) != len(profile_keys):
        refuse("profile tuple holds duplicate keys")
    profile.sort(key=lambda row: row[0])

    # Fixed key order (MANIFEST_KEYS); nested orders mirror renderFixture:
    # rows as {"path","sha256"} / {"name","sha256"}, producer as
    # {"kind","bootstrap_only"}, toolchain as {"ghc_version","jdk_profile"}.
    manifest = {
        "archive": {"path": archive, "sha256": archive_sha},
        "classes": classes,
        "docs": [{"path": path, "sha256": sha} for path, sha in docs],
        "feature_manifest_sha256": feature_sha,
        "frontend_sha256": frontend_sha,
        "index": {"path": index_json, "sha256": index_sha},
        "licenses": [{"name": name, "sha256": sha} for name, sha in licenses],
        "manifest": SCHEMA_TAG,
        "producer": {"kind": args.producer, "bootstrap_only": True},
        "producer_receipt_sha256": receipt_sha,
        "profile": {key: value for key, value in profile},
        "toolchain": {"ghc_version": ghc_version, "jdk_profile": jdk_profile},
        "writer_version": writer_version,
    }
    assert list(manifest.keys()) == MANIFEST_KEYS, "manifest key order drift"
    assert "executable_entry" not in manifest and "main_class" not in manifest

    text = json.dumps(manifest, indent=2, ensure_ascii=False) + "\n"
    parent = os.path.dirname(os.path.abspath(args.out))
    fd, tmp_name = tempfile.mkstemp(dir=parent, prefix=".boot-archive-manifest-", suffix=".tmp")
    try:
        with os.fdopen(fd, "w", encoding="utf-8", newline="\n") as handle:
            handle.write(text)
        os.replace(tmp_name, args.out)
    except BaseException:
        try:
            os.unlink(tmp_name)
        except OSError:
            pass
        raise
    return 0


if __name__ == "__main__":
    sys.exit(main())
