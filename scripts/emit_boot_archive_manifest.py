#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""emit_boot_archive_manifest: emit the installer-owned boot-archive-manifest.json.

BUILD-TIME ONLY script (same standing as scripts/emit_frontend_producer_seeds.py
and scripts/demo_bootlib_index.py): it runs at installer setup time to describe
a prebuilt boot-library archive. It is NEVER used by the production compiler
path and never reimplements assembly or semantic validation.

The emitted document mirrors the ``boot-archive-manifest/2`` schema parsed by
``parseBootArchiveManifest`` in native-hs/driver/BootArchiveReuse.hs:
exact tag ``boot-archive-manifest/2`` in the ``manifest`` field and exactly the
``manifestKeys`` key set (``archive, classes, docs, feature_manifest_sha256,
frontend_sha256, index, licenses, manifest, producer, link_metadata,
producer_inputs, producer_receipt_sha256, profile, toolchain, writer_version``).
The ``executable_entry`` / ``main_class`` spellings are never emitted (there
are no CLI flags for them).

Usage::

    python3 scripts/emit_boot_archive_manifest.py \\
        --index-index-json bootlib.index.json --archive bootlib.jar \\
        --archive-sha256 64HEX --index-sha256 64HEX \\
        --frontend-sha256 64HEX --ghc-version VER --jdk-profile PROF \\
        --writer-version VER --producer reference-java-bootstrap|native \\
        --producer-receipt-sha256 64HEX --feature-sha256 64HEX \\
        --producer-input name=sha [--producer-input name=sha ...] \\
        [--license name=sha ...] --profile-key key=value [...]
    [--expect-module Mod.Name ...] --out manifest.json

Behavior: docs rows (``path`` + ``sha256``, index order preserved) are read from
the bootlib index JSON; archive classes (``*.class``) and Linker metadata
names (``*.link.json``, names only like the class inventory: the archive
digest already binds the stored bytes) are listed with ``zipfile`` (sorted
unique, exact both-directions stem pairing); exactly one non-class entry
``META-INF/MANIFEST.MF`` is tolerated and every other non-class/non-link entry
(including ``META-INF/ghcjvm/`` receipts, duplicates, directory entries)
refuses; licenses are sorted by name with unique names; producer inputs must be
exactly ``{compiler.jar, rts.jar, bcprov.jar}`` (sorted by name, unique);
profile is a string-pair object; toolchain is ``{ghc_version, jdk_profile}``;
the profile always binds ``ghc_jvm_link_schema=3`` (the INV-COMP-008
``ghc-jvm-link/3`` cache epoch, inside the existing manifest/2 free-form
profile map -- not a new manifest key): a caller-supplied different
value refuses, an absent one is inserted, so no emitted manifest can
validate as fresh for a retired link-v2 archive or warm copy;
each ``--expect-module`` stem (e.g. a staged boot-inventory module) must be
present as an index doc stem (``<Stem>.jstg.json`` basename), duplicates
refuse. Any malformed input, empty docs, missing expected module, or
inventory violation refuses loudly (exit 2, stderr) and writes nothing.
Output is deterministic canonical JSON (sorted keys at every level,
no whitespace, no trailing newline, atomic write): exactly the contract
the Java discovery reader (``ghcjvm.rts.Json``) parses, which refuses
whitespace, unsorted keys, and non-canonical escapes.
"""

from __future__ import annotations

import argparse
import json
import os
import sys
import tempfile
import zipfile

SCHEMA_TAG = "boot-archive-manifest/2"
#: INV-COMP-008 cache epoch (mirror of boot_archive_stamp.LINK_SCHEMA_VERSION):
#: the ghc-jvm-link format version this manifest is bound to, carried in
#: the existing free-form profile map so no new manifest key is added.
LINK_FORMAT = "ghc-jvm-link"
LINK_SCHEMA_VERSION = 3
LINK_SCHEMA_PROFILE_KEY = "ghc_jvm_link_schema"

#: Exact key set from BootArchiveReuse.manifestKeys; the emit order below
#: follows this list so output bytes are deterministic. Schema-2 appends
#: link_metadata and producer_inputs after producer (not alphabetical).
MANIFEST_KEYS = [
    "archive",
    "classes",
    "docs",
    "feature_manifest_sha256",
    "frontend_sha256",
    "index",
    "licenses",
    "link_metadata",
    "manifest",
    "producer",
    "producer_inputs",
    "producer_receipt_sha256",
    "profile",
    "toolchain",
    "writer_version",
]


def canonical_dumps(value: object) -> str:
    """Render canonical JSON: sorted keys, no whitespace, canonical escapes.

    The Java discovery reader (``ghcjvm.rts.Json``) parses manifests as
    canonical JSON only: ASCII whitespace outside strings, unsorted or
    duplicate keys, and non-canonical escapes all refuse. ``json.dumps``
    cannot spell this contract (indented output, ``\\n``/``\\t``
    shorthand escapes), so the emitter renders manifests with this
    exact encoder instead: objects sort keys by code point, strings
    escape only ``\\"``, ``\\\\``, and ``\\u00xx`` (lowercase, control
    characters only), and the only values are strings, booleans,
    lists, and objects. Anything else refuses rather than guessing.
    """
    if isinstance(value, str):
        out = ['"']
        for ch in value:
            code = ord(ch)
            if ch == '"':
                out.append('\\"')
            elif ch == '\\':
                out.append('\\\\')
            elif code < 0x20:
                out.append('\\u%02x%02x' % (0, code))
            else:
                out.append(ch)
        out.append('"')
        return ''.join(out)
    if value is True:
        return 'true'
    if value is False:
        return 'false'
    if isinstance(value, dict):
        items = sorted(value.items(), key=lambda item: item[0])
        return '{' + ','.join(
            canonical_dumps(key) + ':' + canonical_dumps(item_value)
            for key, item_value in items
        ) + '}'
    if isinstance(value, (list, tuple)):
        return '[' + ','.join(canonical_dumps(item) for item in value) + ']'
    raise SystemExit(
        "emit_boot_archive_manifest: refusing: manifest holds a "
        f"non-JSON-scalar value of type {type(value).__name__}"
    )

MANIFEST_ENTRY = "META-INF/MANIFEST.MF"
LINK_SUFFIX = ".link.json"
CLASS_SUFFIX = ".class"
PRODUCER_KINDS = ("reference-java-bootstrap", "native")
#: Exact producer-input set: unknown names refuse, missing names refuse.
REQUIRED_PRODUCER_INPUTS = ("bcprov.jar", "compiler.jar", "rts.jar")
_REQUIRED_PRODUCER_INPUT_SET = frozenset(REQUIRED_PRODUCER_INPUTS)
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
    if not name.endswith(CLASS_SUFFIX):
        return False
    if "\\" in name:
        return False
    if name.startswith("/"):
        return False
    for segment in name.split("/"):
        if segment in ("", ".", ".."):
            return False
    return True


def valid_link_name(name: str) -> bool:
    """Mirror the Linker metadata entry shape: ASCII, slash-separated, no
    empty/dot/dotdot segments, no backslashes, and a ``.link.json`` suffix."""
    if not name:
        return False
    if any(ord(c) > 127 for c in name):
        return False
    if not name.endswith(LINK_SUFFIX):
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
    seen_paths: set[str] = set()
    for path, _ in rows:
        if path in seen_paths:
            refuse(f"index docs[] holds a duplicate path {path!r}")
        seen_paths.add(path)
    return rows


def list_archive_inventory(archive_path: str) -> tuple[list[str], list[str]]:
    """Inventory classes plus Linker metadata names with exact stem pairing.

    Returns ``(classes, links)`` where both are sorted name lists. Every
    ``*.link.json`` stem must have a same-stem ``.class`` entry and vice
    versa; any other non-class, non-link entry except exactly
    ``META-INF/MANIFEST.MF`` refuses (receipts are never silently admitted
    or stripped). Names only: the whole-archive digest already binds the
    stored entry bytes, exactly like the class inventory.
    """
    try:
        handle = zipfile.ZipFile(archive_path, "r")
    except (OSError, zipfile.BadZipFile) as exc:
        refuse(f"cannot read archive {archive_path!r}: {exc}")
    with handle:
        names = handle.namelist()
        if len(set(names)) != len(names):
            refuse(f"archive {archive_path!r} holds duplicate entry names")
        classes: list[str] = []
        links: list[str] = []
        seen_manifest = False
        for name in names:
            if name.endswith("/"):
                refuse(f"archive {archive_path!r} holds a directory entry {name!r}")
            if name == MANIFEST_ENTRY:
                if seen_manifest:
                    refuse(f"archive {archive_path!r} holds a duplicate {MANIFEST_ENTRY!r}")
                seen_manifest = True
                continue
            if valid_class_name(name):
                classes.append(name)
                continue
            if name.endswith(LINK_SUFFIX):
                if not valid_link_name(name):
                    refuse(f"archive {archive_path!r} holds a malformed link entry {name!r}")
                links.append(name)
                continue
            refuse(f"archive {archive_path!r} holds an unexpected entry {name!r}")
    if not classes:
        refuse(f"archive {archive_path!r} class inventory is empty")
    if len(set(classes)) != len(classes):
        refuse(f"archive {archive_path!r} holds duplicate class names")
    if len(set(links)) != len(links):
        refuse(f"archive {archive_path!r} holds duplicate link names")
    classes_sorted = sorted(classes)
    links_sorted = sorted(links)
    class_stems = {name[: -len(CLASS_SUFFIX)] for name in classes_sorted}
    link_stems = {name[: -len(LINK_SUFFIX)] for name in links_sorted}
    for name in links_sorted:
        stem = name[: -len(LINK_SUFFIX)]
        if stem not in class_stems:
            refuse(
                f"archive {archive_path!r} holds an unpaired link entry {name!r} "
                f"(no same-stem {CLASS_SUFFIX} entry)"
            )
    for name in classes_sorted:
        stem = name[: -len(CLASS_SUFFIX)]
        if stem not in link_stems:
            refuse(
                f"archive {archive_path!r} holds an unpaired class entry {name!r} "
                f"(no same-stem {LINK_SUFFIX} entry)"
            )
    return classes_sorted, links_sorted


def parse_producer_inputs(raw_items: list[str]) -> list[tuple[str, str]]:
    """Parse ``--producer-input name=sha256`` rows: exactly the required set,
    sorted by name, unique names, unknown or missing names refuse."""
    rows: list[tuple[str, str]] = []
    seen: set[str] = set()
    for raw in raw_items:
        name, sha = parse_name_sha(raw, "--producer-input", "name=sha256")
        if name not in _REQUIRED_PRODUCER_INPUT_SET:
            refuse(f"--producer-input holds an unknown name (got {raw!r})")
        rows.append((name, sha))
        seen.add(name)
    if len(seen) != len(rows):
        refuse("producer input inventory holds duplicate names")
    missing = [want for want in REQUIRED_PRODUCER_INPUTS if want not in seen]
    if missing:
        refuse(f"producer input inventory is missing {missing[0]!r}")
    rows.sort(key=lambda row: row[0])
    return rows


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
    parser.add_argument("--producer-input", dest="producer_inputs", action="append", default=[])
    parser.add_argument("--profile-key", dest="profile_keys", action="append", default=[])
    parser.add_argument("--expect-module", dest="expect_modules", action="append", default=[])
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
    classes, links = list_archive_inventory(archive)
    producer_inputs = parse_producer_inputs(args.producer_inputs)

    # Coverage gate for staged boot-inventory classes: every expected
    # module stem must be present as an index doc stem.
    doc_stems = {
        (path.rsplit("/", 1)[-1][:-len(".jstg.json")]
         if path.endswith(".jstg.json") else path.rsplit("/", 1)[-1])
        for path, _ in docs
    }
    seen_expected: set[str] = set()
    for stem in args.expect_modules:
        if not stem or "\0" in stem:
            refuse(f"--expect-module must name a non-empty NUL-free stem (got {stem!r})")
        if stem in seen_expected:
            refuse(f"--expect-module holds a duplicate stem {stem!r}")
        seen_expected.add(stem)
        if stem not in doc_stems:
            refuse(
                f"--expect-module {stem!r} is absent from the index docs "
                "(staged inventory missing from the snapshot)"
            )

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
    # INV-COMP-008 epoch binding (see module docstring): refuse any
    # caller-supplied link epoch other than the current one; insert it
    # when absent so the emitted profile can never silently carry a
    # retired ghc-jvm-link/2 (or missing) epoch into a warm reuse.
    bound = [v for k, v in profile if k == LINK_SCHEMA_PROFILE_KEY]
    if bound and bound[0] != str(LINK_SCHEMA_VERSION):
        refuse(
            f"--profile-key {LINK_SCHEMA_PROFILE_KEY} must be "
            f"{LINK_SCHEMA_VERSION} ({LINK_FORMAT}/{LINK_SCHEMA_VERSION} "
            f"cache epoch; got {bound[0]!r})"
        )
    if not bound:
        profile.append((LINK_SCHEMA_PROFILE_KEY, str(LINK_SCHEMA_VERSION)))
        profile.sort(key=lambda row: row[0])

    # Canonical rendering (see canonical_dumps): every object sorts
    # keys by code point and no whitespace is emitted, exactly the
    # contract the Java discovery reader parses. Fixed key order
    # (MANIFEST_KEYS, already sorted); nested orders: docs rows as
    # {"path","sha256"}, licenses and producer_inputs rows as
    # {"name","sha256"}, classes and link_metadata as plain name
    # strings, producer as {"bootstrap_only","kind"}, toolchain as
    # {"ghc_version","jdk_profile"}.
    manifest = {
        "archive": {"path": archive, "sha256": archive_sha},
        "classes": classes,
        "docs": [{"path": path, "sha256": sha} for path, sha in docs],
        "feature_manifest_sha256": feature_sha,
        "frontend_sha256": frontend_sha,
        "index": {"path": index_json, "sha256": index_sha},
        "licenses": [{"name": name, "sha256": sha} for name, sha in licenses],
        "link_metadata": links,
        "manifest": SCHEMA_TAG,
        "producer": {"kind": args.producer, "bootstrap_only": True},
        "producer_inputs": [{"name": name, "sha256": sha} for name, sha in producer_inputs],
        "producer_receipt_sha256": receipt_sha,
        "profile": {key: value for key, value in profile},
        "toolchain": {"ghc_version": ghc_version, "jdk_profile": jdk_profile},
        "writer_version": writer_version,
    }
    assert list(manifest.keys()) == MANIFEST_KEYS, "manifest key order drift"
    assert "executable_entry" not in manifest and "main_class" not in manifest

    text = canonical_dumps(manifest)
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
