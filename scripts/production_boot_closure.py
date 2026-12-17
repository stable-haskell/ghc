#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Combine two boot/closure archives into one production companion jar.

``combine_boot_closure(boot, closure, output)`` writes a single companion
``--boot-jar`` holding every entry of both distinct archives: real STORED
paired ``hs/**/*.class`` and ``hs/**/*.link.json`` entries, paths and data
preserved verbatim, sorted by path, with the deterministic
``(1980, 1, 1, 0, 0, 0)`` timestamp the production 207+Panic companion
uses.  The result carries no directory entries and no Zip64.  Publication
is atomic: the archive is built and re-verified beside the output and
renamed over it only on success, so a refusal leaves any pre-existing
output byte-identical.

Before anything is written, the merged entry set is validated with the
same manifest rules the exe boot-index reader applies (``validate_link_
manifests``, shared with ``production_boot_modules``): genuine schema-3
manifest identities ``(unit, module)`` unique across the union (legacy
``{}`` placeholders stay module-unqualified and collide on module), no binding identity repeated across
manifests, ``class`` equals the entry owner and the unit/module-derived
owner, and every genuine (non-placeholder) manifest pinned to the
``ghc-jvm-link`` v3 / ``ghc-jvm-rts-0.4-draft`` schema.  A legacy
headerless ``{}`` placeholder manifest contributes only its
path-derived module (see ``validate_link_manifests``); the Panic-module
requirement stays ``production_boot_modules``-only, so merging is not
turned into a production-companion check.

Fail closed (``ValueError``, nothing published) on: a missing/empty/
unreadable archive, an entry that is compressed, encrypted, a directory,
Zip64-bearing, duplicated within one archive, or colliding across the two
archives; an invalid path (not ``hs/``-rooted, absolute, empty/``.``/``..``
components, backslashes, or a suffix other than ``.class``/``.link.json``);
an unpaired class or link entry; identical input archives; an output
that would replace an input; or a merged manifest set violating the
rules above.  No Java, no build, no caching layer: this is
deterministic test-harness tooling for Pixel.

CLI: ``production_boot_closure.py <boot> <closure> <output>``, or
``production_boot_closure.py --validate <jar>`` for the strict
installed-harness preflight (``validate_installed_link_archive``).
"""
from __future__ import annotations

import argparse
import hashlib
import json
import os
import struct
import sys
import tempfile
import zipfile
from pathlib import Path

_EPOCH = (1980, 1, 1, 0, 0, 0)
_CLASS = ".class"
_LINK = ".link.json"
_ZIP64_EXTRA = 0x0001


def _invalid(label: str, path: Path, name: str, why: str) -> ValueError:
    return ValueError(f"{label} archive {path}: invalid entry path {name!r}: {why}")


def _validate_path(label: str, path: Path, name: str) -> None:
    if not name or "\x00" in name or "\\" in name:
        raise _invalid(label, path, name, "empty, NUL or backslash in path")
    if name.startswith("/") or name.endswith("/"):
        raise _invalid(label, path, name, "absolute path or directory entry")
    parts = name.split("/")
    if len(parts) < 2 or parts[0] != "hs" or any(p in ("", ".", "..") for p in parts):
        raise _invalid(label, path, name, "want a clean hs/... relative path")
    if name.endswith(_CLASS):
        stem = name[: -len(_CLASS)]
    elif name.endswith(_LINK):
        stem = name[: -len(_LINK)]
    else:
        raise _invalid(label, path, name, "want a .class or .link.json entry")
    if not stem[len("hs/"):]:
        raise _invalid(label, path, name, "empty entry stem")


def _has_zip64_extra(info: zipfile.ZipInfo) -> bool:
    extra = info.extra or b""
    offset = 0
    while offset + 4 <= len(extra):
        header_id, size = struct.unpack_from("<HH", extra, offset)
        if header_id == _ZIP64_EXTRA:
            return True
        offset += 4 + size
    return (info.file_size >= 0xFFFFFFFF or info.compress_size >= 0xFFFFFFFF
            or info.header_offset >= 0xFFFFFFFF)


def _read_archive(label: str, path: Path) -> dict[str, bytes]:
    if not path.is_file():
        raise ValueError(f"{label} archive is not an existing file: {path}")
    if path.stat().st_size == 0:
        raise ValueError(f"{label} archive is empty: {path}")
    if not zipfile.is_zipfile(path):
        raise ValueError(f"{label} archive is not a readable zip archive: {path}")
    entries: dict[str, bytes] = {}
    try:
        with zipfile.ZipFile(path) as zf:
            infos = zf.infolist()
            if not infos:
                raise ValueError(f"{label} archive has no entries: {path}")
            for info in infos:
                name = info.filename
                _validate_path(label, path, name)
                if info.is_dir():
                    raise _invalid(label, path, name, "directory entry")
                if name in entries:
                    raise ValueError(
                        f"{label} archive {path}: duplicate entry {name!r}")
                if info.compress_type != zipfile.ZIP_STORED:
                    raise ValueError(
                        f"{label} archive {path}: entry {name!r} is compressed "
                        f"(type {info.compress_type}); want real STORED entries")
                if info.flag_bits & 0x1:
                    raise ValueError(
                        f"{label} archive {path}: entry {name!r} is encrypted")
                if _has_zip64_extra(info):
                    raise ValueError(
                        f"{label} archive {path}: entry {name!r} uses Zip64")
                entries[name] = zf.read(info)
    except ValueError:
        raise
    except (OSError, zipfile.BadZipFile, zipfile.LargeZipFile, RuntimeError,
            NotImplementedError) as exc:
        raise ValueError(f"{label} archive cannot be read: {path}: {exc}") from exc
    classes = {n[: -len(_CLASS)] for n in entries if n.endswith(_CLASS)}
    links = {n[: -len(_LINK)] for n in entries if n.endswith(_LINK)}
    unpaired = sorted(classes ^ links)
    if unpaired:
        shown = ", ".join(unpaired[:3])
        raise ValueError(
            f"{label} archive {path}: {len(unpaired)} unpaired entries "
            f"(missing .class/.link.json pair), first: {shown}")
    return entries


_LINK_FORMAT = "ghc-jvm-link"
_LINK_VERSION = 3
# Note [pyepoch239 link epoch]: the explicit epoch string bound into the
# closure-archive fingerprint (build_testsuite_closure_jar) so a warm
# v2-era stamp/archive can never hit under v3. Derived from the pinned
# format+version so the epoch cannot drift from the schema it pins.
_LINK_EPOCH = f"{_LINK_FORMAT}-{_LINK_VERSION}"
LINK_EPOCH = _LINK_EPOCH
PRODUCTION_BOOT_PANIC_MODULE = "GHC.Internal.Prim.Panic"
_LINK_RTS_ABI = "ghc-jvm-rts-0.4-draft"
_LINK_TOP_KEYS = frozenset(("format", "version", "rts_abi", "unit", "module",
                            "class", "bindings", "imports", "statics",
                            "constructors", "static_defs"))
_IDENTITY_KEYS = frozenset(("entity", "module", "name", "ns", "unit",
                            "ord", "parent"))


def _manifest_owner(unit, module, where: str) -> str:
    """Entry owner for unit/module, mirroring ``moduleOwner`` exactly
    (``JvmProductionStatics`` / ``ghcjvm.rts.UnitPaths.modulePrefix``):
    ``hs/<escaped unit>/<module with dots as slashes>`` where escaping
    doubles ``z``, maps ``.`` to ``zi`` and hex-escapes the rest."""
    if not isinstance(unit, str) or not unit \
            or any(ord(c) < 0x20 or ord(c) > 0x7E for c in unit):
        raise ValueError(f"{where}: bad unit {unit!r}")
    if not isinstance(module, str) or not module or ".." in module \
            or module.startswith(".") or module.endswith(".") \
            or any(not (c.isascii() and (c.isalnum() or c in "._'"))
                   for c in module):
        raise ValueError(f"{where}: bad module {module!r}")

    def escape(c: str) -> str:
        if c == "z":
            return "zz"
        if c == ".":
            return "zi"
        if c.isalnum() or c in "_-":
            return c
        return "zx" + format(ord(c), "x")

    return "hs/" + "".join(escape(c) for c in unit) + "/" \
        + module.replace(".", "/")


def _identity_key(ident, where: str) -> tuple:
    """Canonical binding identity tuple (the ``identityKey`` fields),
    validated exactly as ``LinkMetadata.decodeIdentity`` does."""
    if not isinstance(ident, dict) or not set(ident) <= _IDENTITY_KEYS:
        raise ValueError(f"{where}: malformed binding identity {ident!r}")
    for field in ("entity", "unit", "module", "name", "ns"):
        if not isinstance(ident.get(field), str) or not ident[field]:
            raise ValueError(f"{where}: identity field {field!r} must be a "
                             f"non-empty string: {ident!r}")
    if ident["entity"] not in ("binding", "constructor"):
        raise ValueError(f"{where}: unknown identity entity {ident['entity']!r}")
    ordinal = ident.get("ord")
    if ordinal is not None and (isinstance(ordinal, bool)
                                or not isinstance(ordinal, int)):
        raise ValueError(f"{where}: identity ord must be a number: {ident!r}")
    parent = ident.get("parent")
    if parent is not None and not isinstance(parent, str):
        raise ValueError(f"{where}: identity parent must be a string: {ident!r}")
    return (ident["entity"], ident["unit"], ident["module"], ident["name"],
            ident["ns"], ordinal, parent)


def _is_root_main_binding(unit: str, ident: dict) -> bool:
    """Boot-index root-main exception (``JvmProductionBootIndex``):
    a home-unit ``main``/``:Main.main`` (``v``, unnumbered) binder."""
    return (unit == "main" and ident.get("unit") == "main"
            and ident.get("module") == ":Main"
            and ident.get("name") == "main" and ident.get("ns") == "v"
            and ident.get("ord") is None)


# Note [pyepoch239 forwarded evidence]: the physical representation
# vocabulary of LinkMetadata.physicalReps / Linker.repCode. A binding
# carrying "forwarded" is a forwarded function definition (producer
# JvmProductionLower stamps only proven function forwarders): the value
# must be Boolean true (never false/1/"true"), kind "function", a
# nonnegative integer label, a positive integer arity covering every
# physical arg_reps entry, and no result_reps/dead_end/bytes/refusal key
# (present including null refuses). Rows without the key keep their
# legacy shape handling, so pure fixture helpers stay intact.
_PHYSICAL_REPS = frozenset((
    "lifted", "unlifted", "boxed", "addr", "int", "int64", "word",
    "word64", "int8", "int16", "int32", "word8", "word16", "word32",
    "double", "float"))


def _validate_forwarded_binding(row: dict, where: str) -> bool:
    """True iff ``row`` is a well-formed forwarded binding (see the
    note above); raises ValueError on any malformed forwarded shape."""
    if "forwarded" not in row:
        return False
    who = row.get("id")
    if row["forwarded"] is not True:
        raise ValueError(f"{where}: binding {who!r}: \"forwarded\" must "
                         f"be Boolean true")
    if row.get("kind") != "function":
        raise ValueError(f"{where}: binding {who!r}: \"forwarded\" is "
                         f"only permitted on a \"function\" binding")
    label = row.get("label")
    if type(label) is not int or label < 0:
        raise ValueError(f"{where}: binding {who!r}: \"forwarded\" "
                         f"requires an integer \"label\" >= 0")
    arity = row.get("arity")
    if type(arity) is not int or arity < 1:
        raise ValueError(f"{where}: binding {who!r}: \"forwarded\" "
                         f"requires a positive integer \"arity\"")
    reps = row.get("arg_reps")
    if not isinstance(reps, list) \
            or any(not isinstance(rep, str) or rep not in _PHYSICAL_REPS
                   for rep in reps):
        raise ValueError(f"{where}: binding {who!r}: \"forwarded\" "
                         f"requires \"arg_reps\" to be an array of valid "
                         f"physical representation strings")
    if arity < len(reps):
        raise ValueError(f"{where}: binding {who!r}: \"forwarded\" "
                         f"requires \"arity\" >= \"arg_reps\" length")
    for forbidden in ("result_reps", "dead_end", "bytes", "refusal"):
        if forbidden in row:
            raise ValueError(f"{where}: binding {who!r}: \"forwarded\" "
                             f"forbids {forbidden!r}")
    return True


def _decode_modified_utf8(raw: bytes) -> str:
    """Decode JVM modified UTF-8 (JVMS 4.4.7), raising ValueError on
    any malformed sequence.  Unlike ordinary UTF-8, NUL is the two-byte
    ``C0 80`` (the production emitter uses it in packed name tables),
    a bare ``00`` byte is invalid, overlong forms other than ``C0 80``
    are invalid, four-byte forms never occur, and supplementary
    characters arrive as a surrogate pair of three-byte units."""
    units: list[int] = []
    i = 0
    while i < len(raw):
        b0 = raw[i]
        if 1 <= b0 <= 0x7F:
            units.append(b0); i += 1
        elif b0 == 0xC0 and i + 1 < len(raw) and raw[i + 1] == 0x80:
            units.append(0); i += 2
        elif 0xC2 <= b0 <= 0xDF and i + 1 < len(raw) \
                and 0x80 <= raw[i + 1] <= 0xBF:
            units.append(((b0 & 0x1F) << 6) | (raw[i + 1] & 0x3F)); i += 2
        elif 0xE0 <= b0 <= 0xEF and i + 2 < len(raw) \
                and 0x80 <= raw[i + 1] <= 0xBF and 0x80 <= raw[i + 2] <= 0xBF:
            cp = ((b0 & 0x0F) << 12) | ((raw[i + 1] & 0x3F) << 6) \
                | (raw[i + 2] & 0x3F)
            if cp < 0x800:
                raise ValueError("overlong modified UTF-8 sequence")
            units.append(cp); i += 3
        else:
            raise ValueError(f"malformed modified UTF-8 byte {b0:#04x}")
    out: list[str] = []
    j = 0
    while j < len(units):
        cp = units[j]
        if 0xD800 <= cp <= 0xDBFF and j + 1 < len(units) \
                and 0xDC00 <= units[j + 1] <= 0xDFFF:
            out.append(chr(0x10000 + ((cp - 0xD800) << 10)
                       + (units[j + 1] - 0xDC00)))
            j += 2
        elif 0xD800 <= cp <= 0xDFFF:
            # A lone surrogate unit is never valid modified UTF-8:
            # supplementary characters arrive as a high/low pair and
            # the JVM class-file parser rejects unpaired halves.
            raise ValueError("unpaired surrogate in modified UTF-8")
        else:
            out.append(chr(cp)); j += 1
    return "".join(out)


def _class_ghc_forwarders(data: bytes, owner: str | None = None):
    """Class-level ``GhcForwarders`` attribute payloads of a class
    file, or None when ``data`` does not parse as a structurally
    complete class file (truncated pool, unknown tag, bad sizes,
    malformed modified UTF-8, or trailing bytes after the class
    attributes).  Mirrors the JDK ClassFile walk of
    Linker.checkForwardedAttribute: constant pool (modified UTF-8,
    JVMS 4.4.7), this/super/interfaces, fields, methods, then the
    class attributes. Never a substring scan.

    Strict structural references (JVMS 4.1/4.4, not a bytecode
    verifier -- type/stack verification stays with the external
    Loader.check/HotSpot lane, and no JDK subprocess runs here):
    the constant pool must be non-empty, long/double second slots
    are holes that no index may reference, every constant-pool
    entry reference must resolve to a present entry of the right
    tag, ``this_class`` must resolve to a Class entry, super and
    interfaces must resolve to distinct valid Class entries
    (super ``0`` only for ``java/lang/Object``), and every field/
    method/attribute name and descriptor index must resolve to a
    Utf8 entry.  When ``owner`` is given (the strict production
    door, where ``owner`` is the manifest/entry stem) the
    ``this_class`` internal name must equal it exactly, so a
    fabricated or foreign class paired with a manifest refuses.
    """
    pos = 0

    def take(n):
        nonlocal pos
        if pos + n > len(data):
            raise ValueError("truncated class file")
        chunk = data[pos:pos + n]
        pos += n
        return chunk

    def u2():
        return int.from_bytes(take(2), "big")

    def u4():
        return int.from_bytes(take(4), "big")

    def attributes(collect):
        found = []
        for _ in range(u2()):
            name_idx = u2()
            if name_idx not in utf8:
                raise ValueError("attribute name is not a Utf8 entry")
            payload = take(u4())
            if collect and utf8[name_idx] == "GhcForwarders":
                found.append(payload)
        return found

    try:
        if take(4) != b"\xca\xfe\xba\xbe":
            return None
        take(4)  # minor, major
        count = u2()
        if count < 2:
            return None  # empty pool: no entry can satisfy this/super
        utf8: dict[int, str] = {}
        cp: dict[int, tuple] = {}
        index = 1
        while index < count:
            tag = take(1)[0]
            if tag == 1:  # Utf8
                size = u2()
                text = _decode_modified_utf8(take(size))
                utf8[index] = text
                cp[index] = (tag, text)
            elif tag in (3, 4):
                take(4)
                cp[index] = (tag,)
            elif tag in (5, 6):
                if index + 1 >= count:
                    return None  # second slot would fall outside pool
                take(8)
                cp[index] = (tag,)
                index += 1  # long/double consume a second (hole) slot
            elif tag in (7, 8, 16, 19, 20):
                cp[index] = (tag, u2())
            elif tag == 15:
                kind = take(1)[0]
                cp[index] = (tag, kind, u2())
            elif tag in (9, 10, 11, 12, 17, 18):
                cp[index] = (tag, u2(), u2())
            else:
                return None
            index += 1

        def is_entry(idx, tags):
            entry = cp.get(idx)
            return entry is not None and entry[0] in tags

        # Every intra-pool reference must resolve (present, not a
        # hole, right tag); forward references are permitted.
        for tag, *vals in cp.values():
            if tag in (7, 8, 16, 19, 20):
                if not is_entry(vals[0], (1,)):
                    return None
            elif tag in (9, 10, 11):
                if not is_entry(vals[0], (7,)) \
                        or not is_entry(vals[1], (12,)):
                    return None
            elif tag == 12:
                if not is_entry(vals[0], (1,)) \
                        or not is_entry(vals[1], (1,)):
                    return None
            elif tag == 15:
                kind, ref = vals
                want = {1: (9,), 2: (9,), 3: (9,), 4: (9,), 5: (10,),
                        6: (10, 11), 7: (10, 11), 8: (10,), 9: (11,)}.get(kind)
                if want is None or not is_entry(ref, want):
                    return None
            elif tag in (17, 18):  # bootstrap index is not a CP index
                if not is_entry(vals[1], (12,)):
                    return None

        def class_name(idx):
            entry = cp.get(idx)
            if entry is None or entry[0] != 7:
                return None
            return utf8.get(entry[1])

        def valid_internal(name):
            return bool(name) and "." not in name and ";" not in name \
                and "[" not in name and not name.startswith("/") \
                and not name.endswith("/") and "//" not in name

        u2()  # access flags
        this_name = class_name(u2())
        super_idx = u2()
        if owner is not None:
            if this_name != owner:
                return None
            if owner == "java/lang/Object":
                if super_idx != 0:
                    return None
            else:
                super_name = class_name(super_idx)
                if super_name is None or super_name == owner \
                        or not valid_internal(super_name):
                    return None
        else:
            if this_name is None or not valid_internal(this_name):
                return None
            if super_idx != 0:
                super_name = class_name(super_idx)
                if super_name is None or super_name == this_name \
                        or not valid_internal(super_name):
                    return None
        for _ in range(u2()):  # interfaces must be valid Class entries
            iface = class_name(u2())
            if iface is None or not valid_internal(iface):
                return None
        for _ in range(2):  # fields, then methods
            for _ in range(u2()):
                u2()  # member access flags
                if u2() not in utf8 or u2() not in utf8:
                    return None  # name/descriptor are not Utf8 entries
                attributes(False)
        found = attributes(True)
        # Complete structure: the walk must consume every byte.  Any
        # trailing garbage means this is not the class file it claims
        # to be, so no forwarding evidence can be trusted from it.
        return found if pos == len(data) else None
    except (ValueError, IndexError):
        return None


def validate_link_manifests(entries: dict[str, bytes], context: str,
                            *, require_current_schema: bool = False,
                            allow_distinct_unit_modules: bool = False) -> set[str]:
    """Manifest module names in an already shape-validated entry set.

    The shared manifest rules both doors apply (``production_boot_
    modules`` for a single companion, ``combine_boot_closure`` for the
    merged union): every manifest carrying a header (all genuine
    production manifests) is checked against the exe boot-index
    reader's actual rules (``JvmProductionBootIndex`` /
    ``LinkMetadata``) -- pinned format/version/RTS ABI and exact v3 top
    keys, ``class`` equals the entry owner and the unit/module-derived
    owner, manifest module names unique across the set, every binding's
    unit (and module, modulo the root-main exception) equals its
    manifest header, and no binding identity repeats across manifests
    (constructor rows are shared boot rows and are deliberately not
    deduplicated).  A manifest with no header at all (the legacy ``{}``
    placeholder shape older tooling wrote) contributes its
    path-derived module only -- the module behind
    ``hs/<unit>/<Module/path>`` for any unit, never a guessed prefix.
    Raises ``ValueError`` on any refusal; callers add their own
    archive-level requirements (e.g. the Panic module) on top.

    ``require_current_schema`` (real installed-harness preflight and
    warm production cache hits only) removes the legacy placeholder
    allowance: every ``.link.json`` must be a genuine pinned
    ``ghc-jvm-link`` schema 3 manifest and at least one must be
    present.  The default keeps the old ``{}`` test-helper contract
    for ``combine_boot_closure`` unchanged.

    ``allow_distinct_unit_modules`` (merged boot+closure production
    doors only) keys genuine schema-3 manifests by exact
    ``(unit, module)`` identity instead of module name alone, so one
    module under two distinct header units (filepath vs
    template-haskell's vendored tree) validates while a duplicate
    ``(unit, module)`` still refuses. The Panic root remains unique
    across units. Legacy ``{}`` placeholders
    carry no unit, so they stay unqualified: they collide with any
    other manifest (legacy or genuine) naming the same module.  The
    returned set remains module names for existing callers.

    Every genuine manifest also gets the boot-index reader's
    forwarded-binding shape (``_validate_forwarded_binding``): a row
    carrying ``forwarded`` must be Boolean true on a ``function``
    with integer label/arity covering valid physical ``arg_reps``
    and no ``result_reps``/``dead_end``/``bytes``/``refusal`` key, and
    imports never carry the key.  Under ``require_current_schema``
    the paired-class evidence is enforced too, with no leniency: the
    paired class must be present and structurally complete (a full
    class-file walk, modified-UTF-8 constant pool, consuming every
    byte, non-empty pool with no referenced holes, ``this_class``
    internal name equal to the manifest/entry owner, valid
    superclass/interface/member/attribute constant-pool references;
    structural checks only -- no JDK verifier or subprocess here,
    full verification stays with the external Loader/HotSpot lane),
    exactly one ``GhcForwarders`` class attribute holding the
    SHA-256 of the exact manifest bytes iff the manifest declares a
    forwarded binding, and none otherwise.  A missing, truncated or
    otherwise unparseable paired class refuses in strict mode
    regardless of ``forwarded`` marking, so a warm production cache
    hit can never reuse classes whose evidence was never read.  The
    default non-strict door never inspects class bytes, keeping the
    pure-fixture contract intact.
    """
    modules: dict[str, str] = {}
    genuine_modules: dict[str, str] = {}
    legacy_modules: dict[str, str] = {}
    manifest_identities: dict[tuple[str, str], str] = {}
    identities: dict[tuple, str] = {}
    seen_links = 0
    for name in sorted(entries):
        if not name.endswith(_LINK):
            continue
        owner = name[: -len(_LINK)]
        unit = None
        seen_links += 1
        where = f"{context}: manifest {name!r}"
        try:
            doc = json.loads(entries[name].decode("utf-8"))
        except (UnicodeDecodeError, ValueError) as exc:
            raise ValueError(f"{where}: not strict UTF-8 JSON: {exc}") from exc
        if not isinstance(doc, dict):
            raise ValueError(f"{where}: manifest must be a JSON object")
        if not doc:
            if require_current_schema:
                raise ValueError(
                    f"{where}: empty placeholder manifest; want a pinned "
                    f"{_LINK_FORMAT} schema {_LINK_VERSION} manifest "
                    f"(format={_LINK_FORMAT!r}, version={_LINK_VERSION}, "
                    f"rts_abi={_LINK_RTS_ABI!r}) -- a legacy {{}} placeholder "
                    f"is not a current installed harness boot jar")
            segments = owner.split("/")
            module = ".".join(segments[2:]) if len(segments) > 2 else ""
            if not module:
                raise ValueError(f"{where}: cannot derive a module name")
        else:
            if set(doc) - _LINK_TOP_KEYS or not _LINK_TOP_KEYS <= set(doc):
                raise ValueError(
                    f"{where}: manifest keys are not the pinned v3 link schema")
            if doc["format"] != _LINK_FORMAT or type(doc["version"]) is not int \
                    or doc["version"] != _LINK_VERSION \
                    or doc["rts_abi"] != _LINK_RTS_ABI:
                raise ValueError(
                    f"{where}: not a pinned production link manifest "
                    f"(expected {_LINK_FORMAT} version {_LINK_VERSION}, "
                    f"rts_abi={_LINK_RTS_ABI!r})")
            unit, module, klass = doc["unit"], doc["module"], doc["class"]
            if klass != owner:
                raise ValueError(
                    f"{where}: owner mismatch: manifest class {klass!r}, "
                    f"entry owner {owner!r}")
            if _manifest_owner(unit, module, where) != owner:
                raise ValueError(
                    f"{where}: owner mismatch: unit/module derive a "
                    f"different entry owner than {owner!r}")
            for field in ("bindings", "imports", "statics", "constructors",
                          "static_defs"):
                if not isinstance(doc[field], list):
                    raise ValueError(f"{where}: {field!r} must be an array")
            for row in doc["imports"]:
                if isinstance(row, dict):
                    if "forwarded" in row:
                        raise ValueError(
                            f"{where}: import {row.get('id')!r} carries "
                            f"\"forwarded\", which is only permitted on a "
                            f"function definition")
                    if "id" in row:
                        # An import identity must decode exactly like a
                        # binding identity; a garbage/missing-field id
                        # (or a non-string unit/module) fails closed
                        # instead of passing as an unchecked row. The
                        # identity is not deduplicated here: imports
                        # legitimately reference bindings owned by
                        # other manifests (or by this one).
                        _identity_key(row["id"], where)
                elif not isinstance(row, str) or not row:
                    raise ValueError(
                        f"{where}: import row must be an object or a "
                        f"non-empty module name, got {row!r}")
            any_forwarded = False
            for row in doc["bindings"]:
                if not isinstance(row, dict) or "id" not in row:
                    raise ValueError(f"{where}: binding row without an id")
                if _validate_forwarded_binding(row, where):
                    any_forwarded = True
                key = _identity_key(row["id"], where)
                ident = row["id"]
                if ident["unit"] != unit:
                    raise ValueError(
                        f"{where}: binding {ident['module']}.{ident['name']} "
                        f"names unit {ident['unit']!r}, header unit is {unit!r}")
                if ident["module"] != module \
                        and not _is_root_main_binding(unit, ident):
                    raise ValueError(
                        f"{where}: binding {ident['module']}.{ident['name']} "
                        f"names module {ident['module']!r}, header module "
                        f"is {module!r}")
                if key in identities:
                    raise ValueError(
                        f"{where}: duplicate binding identity across "
                        f"manifests (also in {identities[key]}): "
                        f"{ident['module']}.{ident['name']}")
                identities[key] = name
            if require_current_schema:
                # Paired GhcForwarders evidence (BootIndex
                # checkPairForwarding / LinkMetadata): the paired
                # class must be present and structurally complete --
                # missing/truncated/unparseable refuses here whether
                # or not the manifest declares a forwarded binding,
                # so strict selection and warm cache hits never reuse
                # a class whose evidence was never actually read.  A
                # manifest declaring any forwarded binding must then
                # pair with exactly one GhcForwarders attribute whose
                # payload is the SHA-256 of these exact manifest
                # bytes; an unmarked manifest must carry none.  Pure
                # fixtures keep their leniency only outside this door:
                # non-strict callers never reach this block.
                class_bytes = entries.get(owner + _CLASS)
                payloads = None if class_bytes is None else \
                    _class_ghc_forwarders(class_bytes, owner)
                if payloads is None:
                    raise ValueError(
                        f"{where}: paired class {owner + _CLASS!r} is "
                        f"missing or not a structurally complete class "
                        f"file; strict production selection requires a "
                        f"complete class walk (no truncated, header-only "
                        f"or otherwise unparseable paired class)")
                if any_forwarded:
                    if len(payloads) != 1:
                        raise ValueError(
                            f"{where}: forwarded bindings require "
                            f"exactly one GhcForwarders attribute on "
                            f"the paired class {owner + _CLASS!r}")
                    if payloads[0] != hashlib.sha256(
                            entries[name]).digest():
                        raise ValueError(
                            f"{where}: GhcForwarders payload mismatch "
                            f"for paired class {owner + _CLASS!r}")
                elif payloads:
                    raise ValueError(
                        f"{where}: paired class {owner + _CLASS!r} "
                        f"carries GhcForwarders but its manifest "
                        f"declares no forwarded binding")
        # The production bootstrap requires exactly one Panic provider.
        # A second header unit cannot supply another copy of this root.
        # Its exact registered owner is checked by the profile-aware
        # companion reader. Ordinary modules may have several providers.
        if allow_distinct_unit_modules and module != PRODUCTION_BOOT_PANIC_MODULE:
            if unit is None:
                clash = legacy_modules.get(module) or genuine_modules.get(module)
                if clash is not None:
                    raise ValueError(
                        f"{context}: duplicate manifest module "
                        f"{module!r} ({clash} and {name})")
                legacy_modules[module] = name
            else:
                key = (unit, module)
                if key in manifest_identities:
                    raise ValueError(
                        f"{context}: duplicate manifest identity "
                        f"{key!r} ({manifest_identities[key]} and {name})")
                if module in legacy_modules:
                    raise ValueError(
                        f"{context}: duplicate manifest module "
                        f"{module!r} ({legacy_modules[module]} and {name})")
                manifest_identities[key] = name
                genuine_modules.setdefault(module, name)
        elif module in modules:
            raise ValueError(
                f"{context}: duplicate manifest module "
                f"{module!r} ({modules[module]} and {name})")
        modules[module] = name
    if require_current_schema and seen_links == 0:
        raise ValueError(
            f"{context}: no .link.json manifests; want at least one pinned "
            f"{_LINK_FORMAT} schema {_LINK_VERSION} manifest")
    return set(modules)


def validate_installed_link_archive(path: Path) -> set[str]:
    """Strict installed-harness boot-jar preflight (INV-COMP-008).

    Reads one archive with the same bounded STORED/pairing rules as
    ``combine_boot_closure`` and requires every ``.link.json`` to be a
    genuine pinned ``ghc-jvm-link`` schema 3 manifest -- no legacy
    ``{}`` placeholder, no v2-era manifest, no missing manifests.
    Returns the manifest module names; raises ``ValueError`` (nothing
    written) on any refusal, so wrappers can fail closed before any
    expensive closure generation.
    """
    path = Path(path)
    entries = _read_archive("installed harness boot", path)
    return validate_link_manifests(
        entries, f"installed harness archive {path}",
        require_current_schema=True, allow_distinct_unit_modules=True)


def _verify_candidate(path: Path, expected: dict[str, bytes]) -> None:
    with zipfile.ZipFile(path) as zf:
        infos = zf.infolist()
        names = [i.filename for i in infos]
        if names != sorted(expected):
            raise ValueError("candidate entry list is not the sorted union")
        for info in infos:
            if info.is_dir() or info.compress_type != zipfile.ZIP_STORED \
                    or info.date_time != _EPOCH or _has_zip64_extra(info):
                raise ValueError(f"candidate entry {info.filename!r} is not "
                                 "deterministic STORED shape")
            if zf.read(info) != expected[info.filename]:
                raise ValueError(f"candidate entry {info.filename!r} data differs")


def combine_boot_closure(boot: Path, closure: Path, output: Path) -> Path:
    """Merge two STORED paired ``hs/**`` archives into one companion jar.

    Deterministic (sorted paths, epoch timestamps, STORED, no directory
    entries, no Zip64) and atomic (renamed over ``output`` only after the
    candidate is written and re-verified).  Raises ``ValueError`` without
    publishing anything on any refusal; see the module docstring.
    """
    boot, closure, output = Path(boot), Path(closure), Path(output)
    boot_key, closure_key, output_key = (boot.resolve(), closure.resolve(),
                                         output.resolve())
    if boot_key == closure_key:
        raise ValueError(f"boot and closure archives must be distinct: {boot}")
    if output_key in (boot_key, closure_key):
        raise ValueError(f"output must not replace an input archive: {output}")
    if not output.parent.is_dir():
        raise ValueError(f"output directory does not exist: {output.parent}")
    merged: dict[str, bytes] = {}
    for label, path in (("boot", boot), ("closure", closure)):
        entries = _read_archive(label, path)
        collisions = sorted(set(merged) & set(entries))
        if collisions:
            raise ValueError(
                f"boot/closure collision on {collisions[0]!r} "
                f"({len(collisions)} colliding paths): {boot} vs {closure}")
        merged.update(entries)
    # Union-level manifest check (module/binding uniqueness, path owner,
    # pinned ABI) before anything is written, let alone renamed over the
    # output: two archives can be path-disjoint yet still collide as
    # modules or bindings in the merged companion.
    validate_link_manifests(merged, "merged boot/closure archive",
                            allow_distinct_unit_modules=True)
    fd, tmp_name = tempfile.mkstemp(prefix=f".{output.name}.", suffix=".tmp",
                                    dir=output.parent)
    tmp = Path(tmp_name)
    try:
        with os.fdopen(fd, "wb") as raw:
            with zipfile.ZipFile(raw, "w", compression=zipfile.ZIP_STORED,
                                 allowZip64=False) as zf:
                for name in sorted(merged):
                    info = zipfile.ZipInfo(name, date_time=_EPOCH)
                    info.compress_type = zipfile.ZIP_STORED
                    info.create_system = 0
                    info.external_attr = 0o100644 << 16
                    zf.writestr(info, merged[name])
            raw.flush()
            os.fsync(raw.fileno())
        _verify_candidate(tmp, merged)
        os.chmod(tmp, 0o644)
        os.replace(tmp, output)
    except BaseException:
        tmp.unlink(missing_ok=True)
        raise
    return output


def main(argv=None) -> int:
    parser = argparse.ArgumentParser(
        description="Combine boot and closure jars into one deterministic "
                    "production companion --boot-jar.")
    parser.add_argument("boot", type=Path, nargs="?",
                        help="boot archive (STORED hs/** pairs)")
    parser.add_argument("closure", type=Path, nargs="?",
                        help="closure archive (STORED hs/** pairs)")
    parser.add_argument("output", type=Path, nargs="?",
                        help="companion jar to publish atomically")
    parser.add_argument("--validate", type=Path, metavar="JAR",
                        help="validate JAR as a current installed harness "
                             "boot jar (every .link.json pinned "
                             "ghc-jvm-link schema 3) and exit")
    args = parser.parse_args(argv)
    if args.validate is not None:
        if args.boot is not None or args.closure is not None \
                or args.output is not None:
            parser.error("--validate JAR takes no boot/closure/output arguments")
        try:
            modules = validate_installed_link_archive(args.validate)
        except (ValueError, OSError, zipfile.BadZipFile,
                zipfile.LargeZipFile) as exc:
            print(f"error: {exc}", file=sys.stderr)
            return 1
        print(f"ok: {args.validate}: {len(modules)} pinned "
              f"{_LINK_FORMAT} schema {_LINK_VERSION} manifests")
        return 0
    if args.boot is None or args.closure is None or args.output is None:
        parser.error("boot, closure and output are required without --validate")
    try:
        combine_boot_closure(args.boot, args.closure, args.output)
    except (ValueError, OSError, zipfile.BadZipFile, zipfile.LargeZipFile) as exc:
        print(f"error: {exc}", file=sys.stderr)
        return 1
    print(args.output)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
