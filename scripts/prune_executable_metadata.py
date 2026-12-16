#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Prune unreachable link bindings from one fixed-entry executable program JAR.

The caller must first validate the ORIGINAL, unpruned program using the
production RTS Linker and its recorded entry root.  In particular, that pass
preserves global ABI, manifest, identity, duplicate and constructor checks
before this utility discards anything.  The CLI requires the original JAR's
SHA-256 from that validation step and verifies the bytes have not changed.

Only `bindings` and `static_defs` in `.link.json` files are filtered.  Class
bytes, labels, imports, static slots, constructor tables, entry metadata,
native data, licenses and all other ZIP payloads stay intact.  This utility
accepts only the compiler's fixed `entry.json` executable shape; it is not a
library-JAR or arbitrary-entry pruning tool. The entry root must carry an
explicit unit (legacy ``main`` or any other named home unit) under the
exact grammar ``[A-Za-z0-9_][A-Za-z0-9_+.-]*`` exactly equal to both the
root binding's unit and every explicitly present declaring manifest unit;
there is no placeholder exception for ``main``. Only the legacy default
``main`` tolerates a declaring manifest that omits its unit (missing
only, never null or an explicit placeholder); a missing manifest unit
for a named unit refuses.

One exception preserves a verified pair instead of rewriting it: a module
whose manifest declares a `forwarded` binding carries a class-level
`GhcForwarders` payload holding the SHA-256 of the WHOLE original manifest
bytes (Linker Note [Checked Forwarding Evidence]).  Dropping any row from
such a manifest would leave the class digest stale and the production
Linker would refuse the pruned program.  Every retained forwarded class
is preserved this way -- including modules no binding reaches, whose
classes stay in the JAR while their manifests would otherwise empty --
so for those modules every binding and static definition is retained
byte-identically and seeded into the same closure traversal, keeping
dependencies of the retained rows too.  The forwarded rows are strictly
re-validated here (mirroring the Linker's ingest contract), reached or
not; a malformed marker refuses the prune rather than preserving or
re-signing an unverified pair.
"""
from __future__ import annotations

import argparse
import hashlib
import io
import json
import os
import re
import sys
import tempfile
import zipfile
from pathlib import Path
from typing import Any

ENTRY_PATH = "META-INF/ghcjvm/entry.json"

_HEX64_RE = re.compile(r"[0-9a-f]{64}")
_UNIT_RE = re.compile(r"[A-Za-z0-9_][A-Za-z0-9_+.-]*")


class PruneError(ValueError):
    """An unsafe, malformed, or unsupported pruning input."""


def _no_duplicate_keys(pairs: list[tuple[str, Any]]) -> dict[str, Any]:
    result: dict[str, Any] = {}
    for key, value in pairs:
        if key in result:
            raise PruneError(f"duplicate JSON key {key!r}")
        result[key] = value
    return result


def _canonical(value: Any) -> str:
    """Render the RTS's canonical JSON subset (JSTG-V2 §1)."""
    if isinstance(value, bool):
        return "true" if value else "false"
    if isinstance(value, int):
        if value < 0 or value >= 2**31:
            raise PruneError(f"JSON integer outside canonical range: {value}")
        return str(value)
    if isinstance(value, str):
        out = ['"']
        for char in value:
            code = ord(char)
            if 0xD800 <= code <= 0xDFFF:
                # Canonical UTF-8 has no lone surrogates (the Haskell
                # compact size walk refuses them the same way); refuse
                # here instead of crashing at encode time.
                raise PruneError("JSON string contains a lone surrogate")
            if char == '"':
                out.append('\\"')
            elif char == "\\":
                out.append("\\\\")
            elif code < 0x20:
                out.append(f"\\u00{code:02x}")
            else:
                out.append(char)
        out.append('"')
        return "".join(out)
    if isinstance(value, list):
        return "[" + ",".join(_canonical(item) for item in value) + "]"
    if isinstance(value, dict):
        keys = list(value)
        if any(not isinstance(key, str) for key in keys):
            raise PruneError("JSON object key is not a string")
        return "{" + ",".join(
            _canonical(key) + ":" + _canonical(value[key]) for key in sorted(keys)
        ) + "}"
    # null, floats, and non-JSON values are refused by the RTS parser.
    raise PruneError(f"unsupported canonical JSON value: {type(value).__name__}")


def _exceeds_depth(value: Any) -> bool:
    """True when container nesting passes the RTS/Haskell cap of 128
    (``Json.MAX_MANIFEST_DEPTH``; scalars add no depth). Iterative so
    adversarial nesting cannot exhaust the Python stack here."""
    stack: list[tuple[Any, int]] = [(value, 0)]
    while stack:
        node, depth = stack.pop()
        if isinstance(node, dict):
            child_depth = depth + 1
            if child_depth > 128:
                return True
            stack.extend((child, child_depth) for child in node.values())
        elif isinstance(node, list):
            child_depth = depth + 1
            if child_depth > 128:
                return True
            stack.extend((child, child_depth) for child in node)
    return False


def _parse_canonical(raw: bytes, what: str) -> Any:
    try:
        text = raw.decode("utf-8", "strict")
        value = json.loads(
            text,
            object_pairs_hook=_no_duplicate_keys,
            parse_float=lambda token: (_ for _ in ()).throw(PruneError(f"fractional number {token}")),
            parse_constant=lambda token: (_ for _ in ()).throw(PruneError(f"invalid number {token}")),
        )
    except RecursionError as exc:
        raise PruneError(f"{what}: invalid canonical JSON: nesting deeper than 128") from exc
    except (UnicodeError, json.JSONDecodeError, PruneError) as exc:
        raise PruneError(f"{what}: invalid canonical JSON: {exc}") from exc
    if _exceeds_depth(value):
        raise PruneError(f"{what}: invalid canonical JSON: nesting deeper than 128")
    try:
        rendered = _canonical(value)
    except (RecursionError, UnicodeError, PruneError) as exc:
        raise PruneError(f"{what}: invalid canonical JSON: {exc}") from exc
    if rendered.encode("utf-8") != raw:
        raise PruneError(f"{what}: JSON is not canonical")
    return value


def _identity_key(value: Any, what: str) -> str:
    if not isinstance(value, dict) or not value:
        raise PruneError(f"{what}: identity must be a non-empty object")
    return _canonical(value)


def _safe_name(name: str) -> None:
    if (not name or name.startswith("/") or "\\" in name
            or any(part in ("", ".", "..") for part in name.rstrip("/").split("/"))):
        raise PruneError(f"unsafe ZIP entry name {name!r}")


def _valid_explicit_unit(value: Any) -> bool:
    """An explicit home-unit id under the exact named-unit grammar:
    ASCII ``[A-Za-z0-9_][A-Za-z0-9_+.-]*`` matched in full. Missing or
    non-string units are never assumed to name any particular unit."""
    return isinstance(value, str) and _UNIT_RE.fullmatch(value) is not None


def _entry_root(raw: bytes) -> tuple[dict[str, Any], str]:
    entry_doc = _parse_canonical(raw, ENTRY_PATH)
    if not isinstance(entry_doc, dict) or set(entry_doc) != {
        "declaring_module", "entry", "io", "schema"
    }:
        raise PruneError(f"{ENTRY_PATH}: unsupported executable-entry record")
    if entry_doc.get("schema") != 1 or entry_doc.get("io") is not True:
        raise PruneError(f"{ENTRY_PATH}: expected schema 1 IO executable entry")
    declaring = entry_doc.get("declaring_module")
    ident = entry_doc.get("entry")
    if not isinstance(declaring, str) or not declaring or not isinstance(ident, dict):
        raise PruneError(f"{ENTRY_PATH}: missing declaring module or root identity")
    # Exact identity shape: no "ord"/"parent" (or any other extra) key, and
    # any nonempty valid explicit unit ("main", "p1-0", ...). Whether that
    # unit also matches the declaring manifest and the root binding is
    # checked against the manifests in _read_program.
    if set(ident) != {"entity", "module", "name", "ns", "unit"} or (
        ident["entity"] != "binding" or ident["module"] != ":Main"
        or ident["name"] != "main" or ident["ns"] != "v"
        or not _valid_explicit_unit(ident["unit"])
    ):
        raise PruneError(
            f"{ENTRY_PATH}: only the recorded unnumbered :Main.main root "
            "with an explicit unit is supported")
    return entry_doc, _identity_key(ident, "entry root")


def _validate_entry_against_manifests(
    entry_doc: dict[str, Any],
    root_key: str,
    manifests: dict[str, dict[str, Any]],
    bindings: dict[str, tuple[str, dict[str, Any]]],
) -> None:
    """Fail closed unless manifest unit == binding unit == entry unit and
    the exact root binding is declared by the declaring module's manifest.

    Duplicate manifests/bindings have already been refused while collecting
    them (one manifest per module, one binding per canonical identity), so
    an exact root-key match here names at most one binding. A missing
    binding unit never defaults to the entry unit. Every explicitly
    present manifest unit must exactly equal the entry unit, including
    ``main`` -- no placeholder exception, so an explicit mismatched,
    null or malformed manifest unit refuses for ``main`` too. The sole
    legacy exception is a declaring manifest that omits its unit when
    the entry unit is ``main`` (missing only); a missing manifest unit
    for a named unit refuses.
    """
    declaring = entry_doc["declaring_module"]
    entry_unit = entry_doc["entry"]["unit"]
    manifest = manifests.get(declaring)
    if manifest is None:
        raise PruneError(
            f"entry declaring module {declaring!r} has no link manifest")
    manifest_unit = manifest.get("unit")
    if "unit" not in manifest:
        if entry_unit != "main":
            raise PruneError(
                "entry unit does not match the declaring manifest unit")
    elif not _valid_explicit_unit(manifest_unit) or manifest_unit != entry_unit:
        raise PruneError(
            "entry unit does not match the declaring manifest unit")
    root = bindings.get(root_key)
    if root is None:
        raise PruneError("recorded entry root is absent from the link manifests")
    root_module, root_binding = root
    if root_module != declaring:
        raise PruneError(
            "recorded entry root is not declared by entry.json's declaring module")
    binding_id = root_binding.get("id")
    binding_unit = binding_id.get("unit") if isinstance(binding_id, dict) else None
    if not _valid_explicit_unit(binding_unit) or binding_unit != entry_unit:
        raise PruneError("entry unit does not match the root binding unit")


def _read_program(snapshot: bytes) -> tuple[
    list[zipfile.ZipInfo], dict[str, bytes], dict[str, dict[str, Any]],
    dict[str, tuple[str, dict[str, Any]]], str, dict[str, str], set[str], dict[str, Any], bytes,
]:
    # Note [B3 hoisted entry-name validation]: the duplicate-name check used
    # to build the name list and then a throwaway ``set`` over it (two
    # passes), and ``main``/``prune_program_jar`` re-ran inline
    # ``re.fullmatch`` patterns on every call. The fused loop below builds
    # both in one pass (same duplicate error precedence: before the
    # ``_safe_name`` walk), and ``_HEX64_RE`` is compiled once at import.
    try:
        archive = zipfile.ZipFile(io.BytesIO(snapshot), "r")
    except zipfile.BadZipFile as exc:
        raise PruneError(f"cannot read program JAR: {exc}") from exc
    with archive:
        infos = archive.infolist()
        names: list[str] = []
        seen_names: set[str] = set()
        for info in infos:
            names.append(info.filename)
            seen_names.add(info.filename)
        if len(seen_names) != len(names):
            raise PruneError("program JAR has duplicate ZIP entry names")
        for name in names:
            _safe_name(name)
        corrupt = archive.testzip()
        if corrupt is not None:
            raise PruneError(f"corrupt ZIP payload: {corrupt}")
        contents = {info.filename: archive.read(info) for info in infos if not info.is_dir()}
        archive_comment = archive.comment

    if ENTRY_PATH not in contents:
        raise PruneError("program JAR has no compiler-recorded entry.json")
    entry_doc, root_key = _entry_root(contents[ENTRY_PATH])

    manifests: dict[str, dict[str, Any]] = {}
    bindings: dict[str, tuple[str, dict[str, Any]]] = {}
    constructor_keys: set[str] = set()
    module_by_link_path: dict[str, str] = {}
    for name, raw in contents.items():
        if not name.endswith(".link.json"):
            continue
        doc = _parse_canonical(raw, name)
        if not isinstance(doc, dict):
            raise PruneError(f"{name}: link manifest must be an object")
        module = doc.get("module")
        if not isinstance(module, str) or not module:
            raise PruneError(f"{name}: missing module name")
        if module in manifests:
            raise PruneError(f"{name}: duplicate manifest for module {module}")
        if doc.get("format") != "ghc-jvm-link" or doc.get("version") != 3:
            raise PruneError(f"{name}: expected ghc-jvm-link version 3")
        if not isinstance(doc.get("rts_abi"), str) or not doc["rts_abi"]:
            raise PruneError(f"{name}: missing RTS ABI")
        # Mirror only fields the Linker constructor validates globally. Class
        # bytes, import slots, and static plans are validated when reachable by
        # the production Linker; this transform must not reject additional
        # otherwise-valid unreachable records.
        for field in ("bindings", "constructors"):
            if not isinstance(doc.get(field), list):
                raise PruneError(f"{name}: {field} must be an array")
        for index, constructor in enumerate(doc["constructors"]):
            if not isinstance(constructor, dict):
                raise PruneError(f"{name}: constructor {index} must be an object")
            constructor_keys.add(
                _identity_key(constructor.get("id"), f"{name}: constructor {index}")
            )
        manifests[module] = doc
        module_by_link_path[name] = module
        for index, binding in enumerate(doc["bindings"]):
            if not isinstance(binding, dict):
                raise PruneError(f"{name}: binding {index} must be an object")
            key = _identity_key(binding.get("id"), f"{name}: binding {index}")
            if key in bindings:
                raise PruneError(f"{name}: duplicate binding identity {key}")
            bindings[key] = (module, binding)

    if not manifests:
        raise PruneError("program JAR contains no link manifests")
    _validate_entry_against_manifests(entry_doc, root_key, manifests, bindings)
    return (infos, contents, manifests, bindings, root_key, module_by_link_path,
            constructor_keys, entry_doc, archive_comment)


def _roots(
    entry_root: str,
    entry_doc: dict[str, Any],
    bindings: dict[str, tuple[str, dict[str, Any]]],
) -> set[str]:
    root = bindings.get(entry_root)
    if root is None:
        raise PruneError("recorded entry root is absent from the link manifests")
    if root[0] != entry_doc["declaring_module"]:
        raise PruneError("recorded entry root is not declared by entry.json's declaring module")
    roots = {entry_root}
    flush_matches = [key for key, (module, binding) in bindings.items()
                     if module == "GHC.Internal.TopHandler"
                     and isinstance(binding.get("id"), dict)
                     and binding["id"].get("module") == module
                     and binding["id"].get("name") == "flushStdHandles"
                     and "ord" not in binding["id"]]
    if len(flush_matches) > 1:
        raise PruneError("ambiguous GHC.Internal.TopHandler.flushStdHandles root")
    if flush_matches:
        roots.add(flush_matches[0])
    display_matches = [key for key, (module, binding) in bindings.items()
                       if module == "GHC.Internal.Exception.Type"
                       and isinstance(binding.get("id"), dict)
                       and binding["id"].get("module") == module
                       and binding["id"].get("name") == "displayExceptionWithInfo"
                       and "ord" not in binding["id"]]
    if len(display_matches) > 1:
        raise PruneError(
            "ambiguous GHC.Internal.Exception.Type.displayExceptionWithInfo root")
    if display_matches:
        roots.add(display_matches[0])
    return roots


def _reachable(
    roots: set[str], manifests: dict[str, dict[str, Any]],
    bindings: dict[str, tuple[str, dict[str, Any]]],
    constructor_keys: set[str],
) -> set[str]:
    # Linker.firstVisit looks only in the defining module and selects the last
    # matching static definition. Preserve that behavior instead of merging
    # definitions from unrelated modules or rejecting opaque unreachable rows.
    static_defs: dict[str, dict[str, dict[str, Any]]] = {}
    for module, doc in manifests.items():
        defs: dict[str, dict[str, Any]] = {}
        rows = doc.get("static_defs")
        if isinstance(rows, list):
            for definition in rows:
                if isinstance(definition, dict) and "id" in definition:
                    try:
                        defs[_identity_key(definition["id"], f"{module}: static definition")] = definition
                    except PruneError:
                        # The canonical production prepass owns malformed
                        # identities. Leave malformed unreachable records alone.
                        continue
        static_defs[module] = defs

    reached: set[str] = set()
    work = list(roots)
    while work:
        key = work.pop()
        if key in reached:
            continue
        item = bindings.get(key)
        if item is None:
            raise PruneError(f"reachable binding is missing: {key}")
        module, binding = item
        is_addr = binding.get("kind") == "addr"
        refs = binding.get("refs")
        if is_addr:
            # A static addr argument needs the addr binding itself. It may
            # omit refs; when refs are present as a list, preserve their
            # normal Linker reachability dependencies too.
            reached.add(key)
            if not isinstance(refs, list):
                continue
        elif not isinstance(refs, list):
            raise PruneError(f"reachable binding {key} has no refs array")
        else:
            reached.add(key)
        for ref in refs:
            if not isinstance(ref, dict):
                raise PruneError(f"binding {key} has a non-object reference")
            if ref.get("entity") == "binding":
                work.append(_identity_key(ref, f"reference from {key}"))
            elif ref.get("entity") == "constructor":
                constructor_key = _identity_key(ref, f"constructor reference from {key}")
                if constructor_key not in constructor_keys:
                    raise PruneError(f"reachable binding {key} names a missing constructor")
            else:
                raise PruneError(f"reachable binding {key} has an unsupported reference identity")
            # Constructor tables are deliberately retained in full.
        if binding.get("kind") == "static":
            definition = static_defs.get(module, {}).get(key)
            if definition is None:
                raise PruneError(f"reachable static binding {key} has no static definition")
            args = definition.get("args")
            if not isinstance(args, list):
                raise PruneError(f"static definition {key} has no args array")
            for arg in args:
                if isinstance(arg, dict) and isinstance(arg.get("static"), dict):
                    if (arg["static"].get("entity") == "binding"
                            and arg.get("kind") != "constructor"):
                        work.append(_identity_key(arg["static"], f"static dependency from {key}"))
    return reached


# Linker.repCode vocabulary: physical ABI representation spellings.
_FORWARDED_REPS = frozenset({
    "lifted", "unlifted", "boxed", "addr", "int", "int64", "word", "word64",
    "int8", "int16", "int32", "word8", "word16", "word32", "double", "float",
})


def _validate_forwarded_binding(module: str, binding: dict[str, Any]) -> None:
    """Mirror Linker.validateForwardedBinding for one marked row.

    Only a strictly valid marker may take part in verified-pair
    preservation; anything else refuses fail-closed (no unchecked
    preservation, no re-signing of an unverified pair).
    """
    who = f"{module}: forwarded binding {binding.get('id')!r}"
    if binding.get("forwarded") is not True:
        raise PruneError(f"{who}: \"forwarded\" must be Boolean true")
    if binding.get("kind") != "function":
        raise PruneError(f"{who}: \"forwarded\" is only permitted on a \"function\" binding")
    label = binding.get("label")
    if isinstance(label, bool) or not isinstance(label, int) or label < 0:
        raise PruneError(f"{who}: \"forwarded\" requires an integer \"label\" >= 0")
    arity = binding.get("arity")
    if isinstance(arity, bool) or not isinstance(arity, int) or arity < 1:
        raise PruneError(f"{who}: \"forwarded\" requires a positive integer \"arity\"")
    reps = binding.get("arg_reps")
    if not isinstance(reps, list) or any(
            not isinstance(rep, str) or rep not in _FORWARDED_REPS for rep in reps):
        raise PruneError(f"{who}: \"forwarded\" requires valid physical \"arg_reps\"")
    if arity < len(reps):
        raise PruneError(f"{who}: \"forwarded\" requires \"arity\" >= \"arg_reps\" length")
    if "result_reps" in binding:
        raise PruneError(f"{who}: \"forwarded\" forbids \"result_reps\"")
    if any(key in binding for key in ("dead_end", "bytes", "refusal")):
        raise PruneError(f"{who}: \"forwarded\" forbids \"dead_end\", \"bytes\" and \"refusal\"")


def _preserved_forwarded_modules(
    manifests: dict[str, dict[str, Any]],
) -> set[str]:
    """Modules whose whole manifest is bound into their retained class.

    A module qualifies iff its manifest declares any ``forwarded`` row
    (the class ``GhcForwarders`` attribute exists iff the manifest
    declares one).  Entry reachability is irrelevant: the class entry
    is retained either way, so an entirely unreachable forwarded
    module's manifest must still keep its exact original bytes or the
    retained pair fails whole-class-set forwarding validation.  One
    pass over the manifests; every marked row is validated here.
    """
    preserved: set[str] = set()
    for module, doc in manifests.items():
        marked = [binding for binding in doc["bindings"]
                  if "forwarded" in binding]
        for binding in marked:
            _validate_forwarded_binding(module, binding)
        if marked:
            preserved.add(module)
    return preserved


def prune_program_jar(
    source: Path,
    destination: Path,
    *,
    validated_sha256: str,
) -> dict[str, int | str]:
    """Write a same-payload executable JAR after production Linker validation."""
    source = source.resolve()
    destination = destination.resolve()
    if source == destination:
        raise PruneError("source and destination must be different paths")
    if not _HEX64_RE.fullmatch(validated_sha256):
        raise PruneError("validated_sha256 must be 64 lowercase hexadecimal characters")
    try:
        snapshot = source.read_bytes()
    except OSError as exc:
        raise PruneError(f"cannot read program JAR: {exc}") from exc
    actual_sha256 = hashlib.sha256(snapshot).hexdigest()
    if actual_sha256 != validated_sha256:
        raise PruneError("program JAR changed after production Linker validation")
    (infos, contents, manifests, bindings, root_key, modules_by_path,
     constructor_keys, entry_doc, archive_comment) = _read_program(snapshot)
    roots = _roots(root_key, entry_doc, bindings)
    # Preservation no longer depends on reachability, so there is no
    # fixpoint: compute the forwarded modules once, seed ALL their rows
    # (reached or not) in the same single bindings pass, and run one
    # closure traversal.  Dependencies of retained rows -- including
    # rows of further forwarded modules -- are kept by that traversal.
    preserved_modules = _preserved_forwarded_modules(manifests)
    seeds = {key for key, (module, _binding) in bindings.items()
             if module in preserved_modules}
    reached = _reachable(roots | seeds, manifests, bindings, constructor_keys)

    output_payloads = dict(contents)
    original_binding_count = 0
    kept_binding_count = 0
    original_static_def_count = 0
    kept_static_def_count = 0
    for name in contents:
        if not name.endswith(".link.json"):
            continue
        doc = manifests[modules_by_path[name]]
        original_binding_count += len(doc["bindings"])
        if modules_by_path[name] in preserved_modules:
            # Verified pair: class GhcForwarders payload hashes these exact
            # whole-manifest bytes.  Emit them unchanged (no row dropping,
            # no re-signing); closure above already kept their dependencies.
            kept_binding_count += len(doc["bindings"])
            static_defs = doc.get("static_defs")
            if isinstance(static_defs, list):
                original_static_def_count += len(static_defs)
                kept_static_def_count += len(static_defs)
            continue
        static_defs = doc.get("static_defs")
        doc["bindings"] = [binding for binding in doc["bindings"]
                           if _identity_key(binding.get("id"), name) in reached]
        if isinstance(static_defs, list):
            original_static_def_count += len(static_defs)
            # Keep rows whose identity cannot be safely keyed. The production
            # Linker owns validation for unreachable definitions.
            kept_defs = []
            for definition in static_defs:
                try:
                    key = _identity_key(definition.get("id"), name)
                except (AttributeError, PruneError):
                    kept_defs.append(definition)
                else:
                    if key in reached:
                        kept_defs.append(definition)
            doc["static_defs"] = kept_defs
        kept_binding_count += len(doc["bindings"])
        if isinstance(doc.get("static_defs"), list):
            kept_static_def_count += len(doc["static_defs"])
        output_payloads[name] = _canonical(doc).encode("utf-8")

    destination.parent.mkdir(parents=True, exist_ok=True)
    fd, temporary_name = tempfile.mkstemp(prefix=f".{destination.name}.", suffix=".tmp", dir=destination.parent)
    os.close(fd)
    temporary = Path(temporary_name)
    try:
        with zipfile.ZipFile(temporary, "w", allowZip64=True) as out:
            out.comment = archive_comment
            for info in infos:
                if info.is_dir():
                    payload = b""
                else:
                    payload = output_payloads[info.filename]
                copied = zipfile.ZipInfo(info.filename, info.date_time)
                copied.compress_type = info.compress_type
                copied.comment = info.comment
                copied.create_system = info.create_system
                copied.external_attr = info.external_attr
                copied.internal_attr = info.internal_attr
                copied.extra = b""
                out.writestr(copied, payload)
        with zipfile.ZipFile(temporary, "r") as check:
            if check.testzip() is not None or check.namelist() != [info.filename for info in infos]:
                raise PruneError("written JAR failed entry/payload verification")
        os.replace(temporary, destination)
    except BaseException:
        temporary.unlink(missing_ok=True)
        raise

    return {
        "modules": len(manifests),
        "original_bindings": original_binding_count,
        "kept_bindings": kept_binding_count,
        "original_static_defs": original_static_def_count,
        "kept_static_defs": kept_static_def_count,
        "program_sha256": actual_sha256,
        "original_bytes": len(snapshot),
        "pruned_bytes": destination.stat().st_size,
    }


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--program", required=True, type=Path)
    parser.add_argument("--out", required=True, type=Path)
    parser.add_argument(
        "--validated-sha256", required=True,
        help="SHA-256 of the unchanged original program after production RTS validation",
    )
    args = parser.parse_args(argv)
    if not _HEX64_RE.fullmatch(args.validated_sha256):
        parser.error("--validated-sha256 must be 64 lowercase hexadecimal characters")
    if not args.program.is_file():
        parser.error(f"program JAR does not exist: {args.program}")
    try:
        result = prune_program_jar(
            args.program, args.out, validated_sha256=args.validated_sha256
        )
    except (OSError, PruneError, zipfile.BadZipFile) as exc:
        print(f"metadata-prune: refused: {exc}", file=sys.stderr)
        return 1
    result["out"] = str(args.out.resolve())
    print(json.dumps(result, sort_keys=True))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
