#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Pure-Python ``.jar`` guest fast-path floor scanner.

Parses JVM classfile constant pools with stdlib ``struct`` + ``zipfile``
only (no ``javap``, no JVM), counts compiler-emitted fast-path entry
points per guest module class, and fails closed when a ``--require
KEY>=MIN`` floor is violated.

Method families (exact full-name match):

- ``methods_direct``: ``^b\\d+\\$direct$``
- ``methods_pure``: ``^b\\d+\\$pure$``
- ``methods_pure_rec``: ``^b\\d+\\$pureRec$``
- ``methods_unboxed``: ``^b\\d+\\$unboxed$``
- ``methods_jvm_direct``: ``^b\\d+\\$jvmDirect$``
- ``methods_sdirect``: ``^b\\d+\\$sdirect$``

Constant-pool bootstrap references (any ``CONSTANT_Utf8`` entry naming
the runtime bootstrap class):

- ``classes_with_import_bootstrap``: ``ghcjvm/rts/ImportBootstrap``
- ``classes_with_apply_bootstrap``: ``ghcjvm/rts/ApplyBootstrap``
- ``classes_with_linker_condy_bootstrap``:
  ``ghcjvm/rts/LinkerCondyBootstrap``
"""
from __future__ import annotations

import argparse
import json
import re
import struct
import sys
import zipfile
from pathlib import Path

# CONSTANT pool tags handled by the parser. Tags 5 (long) and 6 (double)
# occupy two constant-pool slots; every other tag occupies one. Indexed
# by tag; 0 means "not a valid fixed tag" (tag 1 is Utf8, handled
# inline; tags 2/13/14 are unused/reserved).
_CP_SIZE: list[int] = [0] * 21
for _tag, _size in (
    (3, 4), (4, 4), (5, 8), (6, 8), (7, 2), (8, 2), (9, 4), (10, 4),
    (11, 4), (12, 4), (15, 3), (16, 2), (17, 4), (18, 4), (19, 2),
    (20, 2),
):
    _CP_SIZE[_tag] = _size

# Single combined fast-path method pattern: one ``match`` call per
# method instead of six (the boot archive holds ~86k methods).
_METHOD_RE = re.compile(
    r"^b\d+\$(direct|pure|pureRec|unboxed|jvmDirect|sdirect)$")
_METHOD_FAMILY: dict[str, str] = {
    "direct": "direct",
    "pure": "pure",
    "pureRec": "pure_rec",
    "unboxed": "unboxed",
    "jvmDirect": "jvm_direct",
    "sdirect": "sdirect",
}

_BOOTSTRAP_KEYS: dict[str, str] = {
    "import_bootstrap": "ghcjvm/rts/ImportBootstrap",
    "apply_bootstrap": "ghcjvm/rts/ApplyBootstrap",
    "linker_condy_bootstrap": "ghcjvm/rts/LinkerCondyBootstrap",
}

# Precompiled validators (was `re.fullmatch` recompiled per --require spec).
_REQUIRE_RE = re.compile(r"\s*([A-Za-z0-9_]+)\s*>=\s*(\d+)\s*")

# Slot suffixes in deterministic report order for the bootstrap scan.
_BOOTSTRAP_SUFFIXES: tuple[str, ...] = (
    "import_bootstrap", "apply_bootstrap", "linker_condy_bootstrap")
_BOOTSTRAP_TOKENS: tuple[str, ...] = tuple(
    _BOOTSTRAP_KEYS[suffix] for suffix in _BOOTSTRAP_SUFFIXES)


class ClassfileError(ValueError):
    """Malformed classfile bytes."""


def _decode_modified_utf8(raw: bytes) -> str:
    """Decode JVMS §4.4.7 Modified UTF-8 ``CONSTANT_Utf8`` bytes.

    Modified UTF-8 encodes ``U+0000`` as ``0xC0 0x80`` (forbidding raw
    ``0x00`` bytes) and supplementary code points as two 3-byte CESU-8
    surrogates (forbidding 4-byte ``0xF0..0xFF`` sequences).
    """
    if 0 in raw:
        raise ClassfileError(
            "invalid Utf8 entry: raw 0x00 byte forbidden in Modified UTF-8")
    if raw and max(raw) >= 0xF0:
        raise ClassfileError(
            "invalid Utf8 entry: 4-byte UTF-8 sequence forbidden in Modified UTF-8")
    try:
        return raw.replace(b"\xc0\x80", b"\x00").decode(
            "utf-8", errors="surrogatepass")
    except UnicodeDecodeError as exc:
        raise ClassfileError(f"invalid Utf8 entry: {exc}") from exc


def parse_classfile(data: bytes) -> tuple[str, list[str], list[str]]:
    """Parse one ``.class`` file.

    Returns ``(class_name, method_names, utf8_constants)`` where
    ``class_name`` is the internal binary name (``a/b/C``), and
    ``utf8_constants`` holds every decoded ``CONSTANT_Utf8`` entry.

    The hot loop uses inline ``struct.unpack_from`` with local
    bindings (no per-entry method dispatch) so a full boot-archive
    scan stays well under the ``< 0.5s`` floor-test budget.
    """
    size_total = len(data)
    if size_total < 10:
        raise ClassfileError(f"classfile too short ({size_total} bytes)")
    magic, _minor, _major, cp_count = struct.unpack_from(">IHHH", data, 0)
    if magic != 0xCAFEBABE:
        raise ClassfileError(f"bad magic 0x{magic:08X}")
    if cp_count < 1:
        raise ClassfileError(f"bad constant_pool_count {cp_count}")
    unpack_from = struct.unpack_from
    find_nul = data.find
    table = _CP_SIZE
    # Index 0 is unused; longs/doubles consume an extra slot.
    utf8: dict[int, str] = {}
    raw_utf8: list[str] = []
    class_name_index: dict[int, int] = {}
    pos = 10
    index = 1
    while index < cp_count:
        if pos >= size_total:
            raise ClassfileError("constant pool overruns classfile")
        tag = data[pos]
        pos += 1
        if tag == 1:
            if pos + 2 > size_total:
                raise ClassfileError("truncated Utf8 entry")
            length = (data[pos] << 8) | data[pos + 1]
            pos += 2
            end = pos + length
            if end > size_total:
                raise ClassfileError("truncated Utf8 bytes")
            if find_nul(0, pos, end) != -1:
                raise ClassfileError(
                    "invalid Utf8 entry: raw 0x00 byte forbidden in Modified UTF-8")
            try:
                text = data[pos:end].decode("utf-8")
            except UnicodeDecodeError:
                text = _decode_modified_utf8(data[pos:end])
            pos = end
            utf8[index] = text
            raw_utf8.append(text)
        elif tag < 21 and table[tag]:
            size = table[tag]
            if pos + size > size_total:
                raise ClassfileError(
                    f"truncated constant pool entry (tag {tag})")
            if tag == 7:
                class_name_index[index] = (
                    (data[pos] << 8) | data[pos + 1])
            pos += size
            if tag == 5 or tag == 6:
                index += 1  # two-slot entry: next index is unusable
        else:
            raise ClassfileError(f"unknown constant pool tag {tag}")
        index += 1

    if pos + 8 > size_total:
        raise ClassfileError("truncated classfile header")
    this_class = (data[pos + 2] << 8) | data[pos + 3]
    interface_count = (data[pos + 6] << 8) | data[pos + 7]
    pos += 8
    if pos + 2 * interface_count > size_total:
        raise ClassfileError("truncated interfaces")
    pos += 2 * interface_count
    if pos + 2 > size_total:
        raise ClassfileError("truncated field count")
    field_count = (data[pos] << 8) | data[pos + 1]
    pos += 2
    for _ in range(field_count):
        if pos + 8 > size_total:
            raise ClassfileError("truncated field")
        attr_count = (data[pos + 6] << 8) | data[pos + 7]
        pos += 8
        for _ in range(attr_count):
            if pos + 6 > size_total:
                raise ClassfileError("truncated attribute header")
            length = (
                (data[pos + 2] << 24) | (data[pos + 3] << 16)
                | (data[pos + 4] << 8) | data[pos + 5])
            pos += 6
            if pos + length > size_total:
                raise ClassfileError("truncated attribute body")
            pos += length
    if pos + 2 > size_total:
        raise ClassfileError("truncated method count")
    method_count = (data[pos] << 8) | data[pos + 1]
    pos += 2
    method_names: list[str] = []
    append_name = method_names.append
    get_utf8 = utf8.get
    for _ in range(method_count):
        if pos + 8 > size_total:
            raise ClassfileError("truncated method")
        name_index = (data[pos + 2] << 8) | data[pos + 3]
        attr_count = (data[pos + 6] << 8) | data[pos + 7]
        pos += 8
        for _ in range(attr_count):
            if pos + 6 > size_total:
                raise ClassfileError("truncated attribute header")
            length = (
                (data[pos + 2] << 24) | (data[pos + 3] << 16)
                | (data[pos + 4] << 8) | data[pos + 5])
            pos += 6
            if pos + length > size_total:
                raise ClassfileError("truncated attribute body")
            pos += length
        name = get_utf8(name_index)
        if name is None:
            raise ClassfileError(
                f"method name_index {name_index} is not a Utf8 entry")
        append_name(name)
    # Trailing class attributes are validated structurally but unused.
    if pos < size_total:
        if pos + 2 > size_total:
            raise ClassfileError("truncated class attribute count")
        remaining = (data[pos] << 8) | data[pos + 1]
        pos += 2
        for _ in range(remaining):
            if pos + 6 > size_total:
                raise ClassfileError("truncated attribute header")
            length = (
                (data[pos + 2] << 24) | (data[pos + 3] << 16)
                | (data[pos + 4] << 8) | data[pos + 5])
            pos += 6
            if pos + length > size_total:
                raise ClassfileError("truncated attribute body")
            pos += length
    if pos != size_total:
        raise ClassfileError(
            f"{size_total - pos} trailing bytes after classfile")
    name_index = class_name_index.get(this_class)
    class_name = utf8.get(name_index) if name_index is not None else None
    if class_name is None:
        raise ClassfileError("this_class does not name a Utf8 entry")
    return class_name, method_names, raw_utf8


def _scan_entries(jar_path: Path) -> list[tuple[str, bytes]]:
    """Read candidate ``.class`` entries from *jar_path*.

    Entries under the ``hs/`` prefix are scanned when any exist
    (guest module classes); otherwise every ``.class`` entry is
    scanned except ``ghcjvm/rts/`` and ``META-INF/``.
    """
    try:
        archive = zipfile.ZipFile(jar_path)
    except (OSError, zipfile.BadZipFile) as exc:
        raise ClassfileError(f"cannot read jar {jar_path}: {exc}") from exc
    with archive:
        names = archive.namelist()
        # Single-pass partition (was `any()` + two extra list passes).
        hs_classes: list[str] = []
        other_classes: list[str] = []
        for n in names:
            if not n.endswith(".class"):
                continue
            if n.startswith("hs/"):
                hs_classes.append(n)
            elif (not n.startswith("ghcjvm/rts/")
                    and not n.startswith("META-INF/")):
                other_classes.append(n)
        wanted = hs_classes if hs_classes else other_classes
        out: list[tuple[str, bytes]] = []
        for name in wanted:
            try:
                out.append((name, archive.read(name)))
            except KeyError as exc:
                raise ClassfileError(
                    f"jar entry {name} vanished: {exc}") from exc
        return out


def audit_jar(jar_path: str | Path) -> dict[str, list[str]]:
    """Scan *jar_path* and return the deterministic fast-path report."""
    result: dict[str, list[str]] = {
        "module_classes": [],
        "classes_with_direct": [],
        "methods_direct": [],
        "classes_with_pure": [],
        "methods_pure": [],
        "classes_with_pure_rec": [],
        "methods_pure_rec": [],
        "classes_with_unboxed": [],
        "methods_unboxed": [],
        "classes_with_jvm_direct": [],
        "methods_jvm_direct": [],
        "classes_with_sdirect": [],
        "methods_sdirect": [],
        "classes_with_import_bootstrap": [],
        "classes_with_apply_bootstrap": [],
        "classes_with_linker_condy_bootstrap": [],
    }
    match_method = _METHOD_RE.match
    family_of = _METHOD_FAMILY.get
    for entry, data in _scan_entries(Path(jar_path)):
        _class_name, methods, utf8s = parse_classfile(data)
        result["module_classes"].append(entry)
        hits: dict[str, list[str]] = {
            "direct": [], "pure": [], "pure_rec": [], "unboxed": [],
            "jvm_direct": [], "sdirect": [],
        }
        for method in methods:
            matched = match_method(method)
            if matched is not None:
                family = family_of(matched.group(1))
                if family is not None:
                    hits[family].append(f"{entry}#{method}")
        for key, found in hits.items():
            if found:
                result[f"classes_with_{key}"].append(entry)
                result[f"methods_{key}"].extend(found)
        # One linear join + C-level substring scans (tokens hoisted to
        # module constants; result keys built from the fixed suffix order).
        blob = "\x00".join(utf8s)
        for suffix, token in zip(_BOOTSTRAP_SUFFIXES, _BOOTSTRAP_TOKENS):
            if token in blob:
                result[f"classes_with_{suffix}"].append(entry)
    for key, value in result.items():
        result[key] = sorted(value)
    return result


def _parse_require(spec: str, valid: set[str]) -> tuple[str, int]:
    """Parse ``KEY>=MIN`` into ``(KEY, MIN)``."""
    match = _REQUIRE_RE.fullmatch(spec)
    if match is None:
        raise ValueError(
            f"malformed --require {spec!r} (expected KEY>=MIN)")
    key, minimum = match.group(1), int(match.group(2))
    if key not in valid:
        raise ValueError(
            f"unknown --require key {key!r} "
            f"(expected one of {', '.join(sorted(valid))})")
    return key, minimum


def check_floors(
    report: dict[str, list[str]], requires: list[str]
) -> list[str]:
    """Evaluate ``--require`` floors; returns violation diagnostics."""
    violations: list[str] = []
    # Single valid-key set shared across specs (was rebuilt per spec).
    valid = set(report)
    for spec in requires:
        key, minimum = _parse_require(spec, valid)
        actual = len(report[key])
        if actual < minimum:
            violations.append(
                f"floor violated: {key} has {actual} < required {minimum}")
    return violations


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        description="Scan a .jar for guest fast-path floors.")
    parser.add_argument("--jar", type=Path, required=True)
    parser.add_argument("--json", action="store_true", default=False,
                        help="print the full JSON report to stdout")
    parser.add_argument("--require", action="append", default=[],
                        metavar="KEY>=MIN",
                        help="fail with exit 2 unless len(report[KEY]) "
                        ">= MIN (repeatable)")
    return parser


def main(argv: list[str] | None = None) -> int:
    args = build_parser().parse_args(argv)
    try:
        report = audit_jar(args.jar)
    except (ClassfileError, ValueError) as exc:
        print(f"audit_jar_fastpaths: {exc}", file=sys.stderr)
        return 2
    try:
        violations = check_floors(report, args.require)
    except ValueError as exc:
        print(f"audit_jar_fastpaths: {exc}", file=sys.stderr)
        return 2
    if args.json:
        print(json.dumps(report, indent=2, sort_keys=True))
    else:
        for key in sorted(report):
            print(f"{key}: {len(report[key])}")
    for violation in violations:
        print(f"audit_jar_fastpaths: {violation}", file=sys.stderr)
    return 2 if violations else 0


if __name__ == "__main__":
    raise SystemExit(main())
