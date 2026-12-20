#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Checked-C companion index for the production testsuite harness.

The production ``exe:ghc`` lane links an approved C companion without
ever invoking a C compiler on caller files: the harness env
``GHC_JVM_TEST_C_INDEX`` names one pinned, immutable Nix store
manifest (``/nix/store/<32 nixhash>-ghc-jvm-pixel-c-companions/
manifest.json``, canonical compact sorted JSON with no trailing
newline) whose entries bind, by exact plain basename and SHA-256 of
the manifest-declared staged files for that basename, the prebuilt
native image
and its 1..8 checked ``ccall`` symbols (legacy signed-integral
void-result shape, the integer-returning shape, or one of the two
exact pinned pointer shapes ``uint8*->uint8`` / ``void**->uint8`` validated by
:func:`validate_signature`). A validated
recipe hands the compiler the explicit plain ``.c`` basename plus
this index path (``GHC_JVM_TEST_C_INDEX``) for its own independent
revalidation of the hashed sources and image; the binding value
``<image-sha256>:<symbol>:<signature>`` is never accepted or emitted
as an environment authority at any step, and any ambient
``GHC_JVM_CHECKED_C_BINDING`` is stripped. No fixture name or
symbol is hardcoded here:
approved fixtures arrive only as provisioned index data.
"""
from __future__ import annotations

import hashlib
import json
import os
import re
import stat
from collections.abc import Mapping
from pathlib import Path

INDEX_ENV = 'GHC_JVM_TEST_C_INDEX'
BINDING_ENV = 'GHC_JVM_CHECKED_C_BINDING'
MAX_INDEX_BYTES = 1048576
MAX_SOURCE_BYTES = 16777216
MAX_DECLARED_SOURCES = 64
MAX_CANDIDATE_READS = 256
MAX_LIBRARIES = 128
# One checked .c may declare 1..8 distinct symbols (unique per label);
# every symbol is validated, never only a selected one.
MAX_SYMBOLS = 8
# 64 hex + ':' + 255-char symbol + ':' + longest signature (ten 6-char
# params + nine commas + '->' + 6-char result = 77), matching the
# Haskell/Java symbol bound; a flat 256 cap refused legal bindings.
MAX_BINDING_LEN = 398

_SHA256_RE = re.compile(r'[0-9a-f]{64}')
_SYMBOL_RE = re.compile(r'[A-Za-z_][A-Za-z0-9_]{0,254}')
_SIGNATURE_RE = re.compile(
    r'(?:void->void'
    # Sole nullary value shape (exact string only): the zero-parameter
    # ``void`` spelling with the full-width signed ``int64`` result.
    # No other nullary result and no mixed ``void`` parameter admits;
    # the 1..10 value lane below is unchanged.
    r'|void->int64'
    # Void-result lane only: the pointer-sized integer tokens
    # ``intptr``/``uintptr`` (C ``intptr_t``/``uintptr_t``, GHC
    # ``IntPtr``/``WordPtr``) ride here as ordinary 64-bit integer
    # values alongside the signed lanes. They are params-only for a
    # ``void`` result: the value lane below never admits them in
    # either position, and no ``uint64`` lane exists anywhere. Mixed
    # lanes keep the legacy 1..8 arity bound.
    r'|(?:int8|int16|int32|int64|intptr|uintptr)'
    r'(?:,(?:int8|int16|int32|int64|intptr|uintptr)){0,7}->void'
    r'|(?:int8|int16|int32|int64|uint8|uint16|uint32)'
    r'(?:,(?:int8|int16|int32|int64|uint8|uint16|uint32)){0,9}'
    r'->(?:int8|int16|int32|int64|uint8|uint16|uint32))'
    # Sole pinned pointer shape (exact string only, never a general
    # pointer grammar): one typed ByteArray parameter spelled
    # ``uint8*`` (C ``uint8_t *``) and a ``uint8`` result.  No other
    # pointee, position, arity or result admits; ``void**``, bare
    # ``addr`` and generic pointers refuse.  This names the consumer
    # obligation, not a runtime permission: producer-side shape
    # admission grants no consumer permission, and the Haskell
    # lowering and Java RTS lanes prove rep ``unlifted`` ByteArray,
    # pin/unpin lifetime and unsafe (non-callback) classification
    # (INV-FFI-002) for themselves before consuming any manifest
    # declaring it.  Admission here is shape-only over provisioned
    # index data (no fixture or symbol name is matched); the single
    # pinned pointer case in the provisioned Nix allowlist is
    # enforced name-free over that data (nix/pixel-c-companions.nix,
    # Note [Two pinned pointer cases]), and exact staged-byte hashes
    # still gate every binding in ``binding_for_libraries``.
    # (Two pinned cases of this shape are provisioned; the shape
    # itself stays sole.)
    r'|uint8\*->uint8'
    # Second exact pinned pointer shape (exact string only, never a
    # general pointer grammar): one anonymous pointer-array parameter
    # spelled ``void**`` (C ``void **arr``) and a ``uint8`` result --
    # the pinned source only compares ``arr[0] == arr[1]`` and returns
    # the boolean as ``uint8``; it never dereferences, stores or
    # escapes either pointer.  Producer admission grants no consumer
    # permission: a consumer may feed it only private anonymous
    # identity tokens in a call-confined segment (never a real heap
    # reference or invented raw guest address), synchronously and
    # read-only, and fail-closed consumers that have no such door
    # refuse this shape outright.
    r'|void\*\*->uint8')
# Nix base32 alphabet (excludes e, o, t, u), as in the Haskell/Java readers.
_STORE_DIR_RE = re.compile(r'[0123456789abcdfghijklmnpqrsvwxyz]{32}-ghc-jvm-pixel-c-companions')
# Haskell isPlainName: alphanumeric first char, [A-Za-z0-9_.-] rest, <=255.
_PLAIN_NAME_RE = re.compile(r'[A-Za-z0-9][A-Za-z0-9_.-]{0,254}')
# One -working-dir component, mirroring the adapter grammar
# (_WORKDIR_COMPONENT_RE / _is_working_dir_value): never '.'/'..',
# never empty, no separators or traversal inside a component.
_WORKDIR_COMPONENT_RE = re.compile(r'[A-Za-z0-9_][A-Za-z0-9_.\-]*')


class CheckedCError(ValueError):
    """Unapproved/missing checked-C evidence; never a pass."""


def validate_signature(signature: object) -> str:
    """One exact checked-C shape, comma-joined with no spaces:
    the sole zero-parameter spelling ``void->void`` (never
    ``->void``, never an inferred zero); or the sole nullary value
    shape ``void->int64`` (exact string only, no other nullary
    result); or the legacy unsafe shape,
    1..8 of int8/int16/int32/int64/intptr/uintptr parameters and a
    void result (``intptr``/``uintptr`` are the pointer-sized integer
    values, params-only here, never a value-lane result); or
    the distinct integer-returning shape, 1..10 parameters drawn
    from int8/int16/int32/int64/uint8/uint16/uint32 and a single
    result drawn from the same seven; or the sole pinned pointer
    shape ``uint8*->uint8`` (exact string only: one ``uint8_t *``
    ByteArray parameter, ``uint8`` result); or the second exact
    pinned pointer shape ``void**->uint8`` (one anonymous
    ``void **`` array parameter, ``uint8`` result). Mixed ``void``
    tokens refuse, as does any uint64 lane in the integer-returning
    shape and any other pointer spelling (``void*``, ``void***``,
    ``addr``, ``uint8*``/``void**`` in any other
    position/arity/result)."""
    if not isinstance(signature, str) \
            or _SIGNATURE_RE.fullmatch(signature) is None:
        raise CheckedCError(
            'checked-C signature must be sole void->void or void->int64, 1..8 of '
            'int8,int16,int32,int64,intptr,uintptr -> void, 1..10 of '
            'int8,int16,int32,int64,uint8,uint16,uint32 -> one of those '
            'seven, or the exact pinned uint8*->uint8 or '
            'void**->uint8, without spaces: '
            '%r' % (signature,))
    return signature


def validate_binding(value: object) -> tuple[str, str, str]:
    """Independently validate ``<sha256>:<symbol>:<signature>``."""
    if not isinstance(value, str) or not value or len(value) > MAX_BINDING_LEN \
            or any(c in value for c in ' \t\r\n\0'):
        raise CheckedCError('checked-C binding is malformed')
    parts = value.split(':')
    if len(parts) != 3:
        raise CheckedCError('checked-C binding must be sha256:symbol:signature')
    digest, symbol, signature = parts
    if _SHA256_RE.fullmatch(digest) is None:
        raise CheckedCError('checked-C binding image hash must be lower hex sha256')
    if _SYMBOL_RE.fullmatch(symbol) is None:
        raise CheckedCError('checked-C binding symbol must be an ASCII C identifier')
    return digest, symbol, validate_signature(signature)


def _unique(pairs):
    out = {}
    for key, item in pairs:
        if key in out:
            raise CheckedCError('duplicate JSON key: %s' % (key,))
        out[key] = item
    return out


def _constant(value):
    raise CheckedCError('non-JSON metadata constant: %s' % (value,))


def _plain_source_name(name: object) -> str:
    if not isinstance(name, str) or '/' in name or '\\' in name \
            or name in ('', '.', '..') or _PLAIN_NAME_RE.fullmatch(name) is None \
            or name != Path(name).name \
            or not (name.endswith('.c') or name.endswith('.h')):
        raise CheckedCError('checked-C source names must be plain .c/.h basenames: %r' % (name,))
    return name


def parse_index(raw: bytes) -> list[dict]:
    """Validate manifest bytes against the pinned v1 schema (pure)."""
    if not isinstance(raw, (bytes, bytearray)) or len(raw) > MAX_INDEX_BYTES:
        raise CheckedCError('checked-C index exceeds %d bytes' % MAX_INDEX_BYTES)
    try:
        value = json.loads(bytes(raw).decode('utf-8'), object_pairs_hook=_unique,
                           parse_constant=_constant)
    except CheckedCError:
        raise
    except (UnicodeDecodeError, json.JSONDecodeError) as error:
        raise CheckedCError('checked-C index is not strict JSON: %s' % (error,)) from error
    if not isinstance(value, dict) or set(value) != {'version', 'libraries'}:
        raise CheckedCError('checked-C index must have exactly version/libraries')
    if type(value['version']) is not int or value['version'] != 1:
        raise CheckedCError('unsupported checked-C index version: %r' % (value['version'],))
    rows = value['libraries']
    if not isinstance(rows, list) or not rows or len(rows) > MAX_LIBRARIES:
        raise CheckedCError('checked-C index library count is outside 1..%d'
                            % MAX_LIBRARIES)
    libraries = []
    seen_images, seen_sha, seen_c = set(), set(), set()
    for row in rows:
        if not isinstance(row, dict) \
                or set(row) != {'sources', 'image', 'sha256', 'symbols'}:
            raise CheckedCError('checked-C library must have exactly '
                                'sources/image/sha256/symbols')
        sources = row['sources']
        if not isinstance(sources, dict) or not sources \
                or len(sources) > MAX_DECLARED_SOURCES:
            raise CheckedCError('checked-C library sources must be an object '
                                'of 1..%d entries' % MAX_DECLARED_SOURCES)
        checked_sources = {}
        for name, digest in sources.items():
            _plain_source_name(name)
            if not isinstance(digest, str) or _SHA256_RE.fullmatch(digest) is None:
                raise CheckedCError('checked-C source hash must be lower hex sha256')
            checked_sources[name] = digest
        if sum(name.endswith('.c') for name in checked_sources) != 1:
            raise CheckedCError('checked-C library must carry exactly one .c source')
        image = row['image']
        if not isinstance(image, str) or '/' in image or '\\' in image \
                or image != Path(image).name \
                or _PLAIN_NAME_RE.fullmatch(image) is None \
                or not (image.endswith('.dylib') or image.endswith('.so')):
            raise CheckedCError('checked-C image must be a plain .dylib/.so basename')
        if not isinstance(row['sha256'], str) \
                or _SHA256_RE.fullmatch(row['sha256']) is None:
            raise CheckedCError('checked-C image hash must be lower hex sha256')
        symbols = row['symbols']
        if not isinstance(symbols, dict) or not 1 <= len(symbols) <= MAX_SYMBOLS:
            raise CheckedCError('checked-C library must carry 1..%d distinct '
                                'symbols' % MAX_SYMBOLS)
        # Every declared symbol is validated (identifier + signature),
        # not only a selected one: a malformed sibling refuses the
        # whole index. Duplicate labels already refused in _unique.
        checked_symbols = {}
        for symbol, signature in symbols.items():
            if _SYMBOL_RE.fullmatch(symbol) is None:
                raise CheckedCError('checked-C symbol must be an ASCII C identifier')
            validate_signature(signature)
            checked_symbols[symbol] = signature
        # Unambiguous index (mirrors Haskell uniqueImages/uniqueCSources and
        # the Java duplicate-sha256 refusal): no image, digest, or .c name
        # may repeat across libraries.  A repeated .c-source digest under
        # distinct names is not refused here (Haskell/Java admit it, and
        # binding still requires the exact staged bytes for the requested
        # plain basename); the Nix provisioning guard alone requires
        # distinct .c hashes for the two pinned pointer cases.
        c_name = next(n for n in checked_sources if n.endswith('.c'))
        if image in seen_images or row['sha256'] in seen_sha or c_name in seen_c:
            raise CheckedCError('checked-C index libraries must be unambiguous')
        seen_images.add(image); seen_sha.add(row['sha256']); seen_c.add(c_name)
        libraries.append({'sources': checked_sources, 'image': image,
                          'sha256': row['sha256'],
                          'symbols': checked_symbols})
    canonical = json.dumps({'version': 1, 'libraries': libraries},
                           sort_keys=True, separators=(',', ':'),
                           ensure_ascii=True).encode('utf-8')
    if bytes(raw) != canonical:
        raise CheckedCError('checked-C index must be canonical compact '
                            'sorted JSON with no trailing newline')
    return libraries


def _check_store_entry(info, directory: bool, what: str) -> None:
    """One pinned store entry, mirroring the RTS loader: never a
    symlink, a directory for the store dir / regular file for the
    manifest, no write bit for anyone, and root-owned -- a
    read-only non-symlink regular file owned by an unprivileged user
    is a spoofable lookalike, not immutable evidence."""
    mode = info.st_mode
    if stat.S_ISLNK(mode):
        raise CheckedCError('%s: pinned %s must never be a symlink' % (INDEX_ENV, what))
    if directory and not stat.S_ISDIR(mode):
        raise CheckedCError('%s: pinned store directory must be a directory' % INDEX_ENV)
    if not directory and not stat.S_ISREG(mode):
        raise CheckedCError('%s: pinned manifest must be a regular file' % INDEX_ENV)
    if mode & 0o222:
        raise CheckedCError('%s: pinned %s must carry no write bits' % (INDEX_ENV, what))
    if info.st_uid != 0:
        raise CheckedCError('%s: pinned %s must be root-owned' % (INDEX_ENV, what))


def _read_pinned_manifest(directory: Path) -> bytes:
    """Bounded manifest bytes read through descriptors pinned to the
    checked store-directory inode: the directory is opened
    non-blocking/no-follow and fstat-checked, the manifest is stat'ed
    and opened relative to that descriptor (never by re-walking the
    path), the opened inode must match the stat'ed identity, be a
    bounded root-owned write-bit-free regular file, and the entry
    must still be that same inode after the counted read. Only the
    manifest is consumed here; the named image is deliberately not
    opened by Python (its name/hash are data, and its root-owned
    regular-file validation stays with the Haskell/Java loaders)."""
    flags = os.O_RDONLY | getattr(os, 'O_NONBLOCK', 0) \
        | getattr(os, 'O_NOFOLLOW', 0) | getattr(os, 'O_CLOEXEC', 0)
    try:
        dir_fd = os.open(directory, flags)
    except OSError as error:
        raise CheckedCError('%s: cannot open pinned store directory: %s'
                            % (INDEX_ENV, error)) from error
    try:
        _check_store_entry(os.fstat(dir_fd), True, 'store directory')
        try:
            before = os.stat('manifest.json', dir_fd=dir_fd, follow_symlinks=False)
        except OSError as error:
            raise CheckedCError('%s: cannot stat pinned manifest: %s'
                                % (INDEX_ENV, error)) from error
        _check_store_entry(before, False, 'manifest')
        if before.st_size > MAX_INDEX_BYTES:
            raise CheckedCError('%s: pinned manifest exceeds %d bytes'
                                % (INDEX_ENV, MAX_INDEX_BYTES))
        try:
            fd = os.open('manifest.json', flags, dir_fd=dir_fd)
        except OSError as error:
            raise CheckedCError('%s: cannot open pinned manifest: %s'
                                % (INDEX_ENV, error)) from error
        try:
            stream = os.fdopen(fd, 'rb')
        except OSError as error:
            os.close(fd)
            raise CheckedCError('%s: cannot open pinned manifest: %s'
                                % (INDEX_ENV, error)) from error
        chunks = []
        total = 0
        with stream:
            opened = os.fstat(stream.fileno())
            _check_store_entry(opened, False, 'manifest')
            if (opened.st_dev, opened.st_ino) != (before.st_dev, before.st_ino) \
                    or opened.st_size > MAX_INDEX_BYTES:
                raise CheckedCError('%s: pinned manifest changed on open or is '
                                    'not bounded' % INDEX_ENV)
            for block in iter(lambda: stream.read(262144), b''):
                total += len(block)
                if total > MAX_INDEX_BYTES:
                    raise CheckedCError('%s: pinned manifest exceeds %d bytes'
                                        % (INDEX_ENV, MAX_INDEX_BYTES))
                chunks.append(block)
            if total != opened.st_size:
                raise CheckedCError('%s: pinned manifest changed during read'
                                    % INDEX_ENV)
        try:
            after = os.stat('manifest.json', dir_fd=dir_fd, follow_symlinks=False)
        except OSError as error:
            raise CheckedCError('%s: cannot re-stat pinned manifest: %s'
                                % (INDEX_ENV, error)) from error
        _check_store_entry(after, False, 'manifest')
        if (after.st_dev, after.st_ino, after.st_size) != \
                (opened.st_dev, opened.st_ino, total):
            raise CheckedCError('%s: pinned manifest changed during read' % INDEX_ENV)
        return b''.join(chunks)
    except CheckedCError:
        raise
    except OSError as error:
        raise CheckedCError('%s: cannot read pinned manifest: %s'
                            % (INDEX_ENV, error)) from error
    finally:
        os.close(dir_fd)


def load_index(raw_path: object) -> list[dict]:
    """Load the pinned immutable store manifest named by the harness env.

    The lexical path must be exactly
    ``/nix/store/<32 nixhash>-ghc-jvm-pixel-c-companions/manifest.json``
    and resolve to itself (no symlink escape). The store directory
    and manifest are then required root-owned, non-symlink,
    write-bit-free, and read through the anchored bounded descriptor
    in :func:`_read_pinned_manifest`. Anything else refuses before
    any caller file is inspected. Staged-source symlinks in the
    caller cwd are a separate, unchanged path (see
    :func:`_hash_staged_source`).
    """
    if not isinstance(raw_path, str) or not raw_path \
            or any(c in raw_path for c in '\0\r\n') \
            or not Path(raw_path).is_absolute():
        raise CheckedCError('%s: need an absolute pinned store manifest path' % INDEX_ENV)
    path = Path(raw_path)
    parts = path.parts
    if len(parts) != 5 or parts[1:3] != ('nix', 'store') \
            or _STORE_DIR_RE.fullmatch(parts[3]) is None \
            or path.name != 'manifest.json':
        raise CheckedCError(
            '%s: need /nix/store/<32 nixhash>-ghc-jvm-pixel-c-companions/'
            'manifest.json' % INDEX_ENV)
    try:
        resolved = path.resolve(strict=True)
    except (OSError, RuntimeError) as error:
        raise CheckedCError('%s: cannot resolve pinned manifest: %s'
                            % (INDEX_ENV, error)) from error
    if resolved != path:
        raise CheckedCError('%s: pinned manifest resolves outside its store '
                            'directory (symlink escape)' % INDEX_ENV)
    return parse_index(_read_pinned_manifest(path.parent))


def _plain_c_arg(c_arg: object) -> str:
    """The supplied ``.c`` token itself: one plain basename, nothing else.

    Absolute paths, ``./``/``sub/`` prefixes, parent traversal and any
    other separator refuse here, before any index or file is touched:
    only an explicit plain ``.c`` positional in the staging cwd rides.
    """
    if not isinstance(c_arg, str) or not c_arg \
            or any(c in c_arg for c in '\0\r\n'):
        raise CheckedCError('checked-C source must be a plain .c positional: %r' % (c_arg,))
    _plain_source_name(c_arg)
    if not c_arg.endswith('.c'):
        raise CheckedCError('checked-C source must be a plain .c positional: %r' % (c_arg,))
    return c_arg


def _staging_root(staging_dir: object) -> Path:
    """Resolved staging root for declared sources: the cwd itself, or
    the cwd's ``<working-dir>`` subdirectory when an effective
    ``-working-dir`` scopes the supplied ``.c`` (the pinned frontend
    offsets every relative input by that directory, regardless of
    token order). The word must pass the adapter working-directory
    grammar (relative, no traversal/absolute/dash-led/blank
    components) and the resolved directory must stay inside the
    resolved cwd: a symlinked component escaping the invocation
    tree refuses here, before any source is read. There is no
    fallback to the cwd when a staging directory is named: the
    effective directory is authoritative, exactly as the frontend
    resolves the ``.c`` token itself.
    """
    cwd = Path.cwd()
    try:
        cwd_resolved = cwd.resolve(strict=True)
    except (OSError, RuntimeError) as error:
        raise CheckedCError('checked-C staging directory unreadable: %s' % (error,)) from error
    if staging_dir is None:
        return cwd_resolved
    if not isinstance(staging_dir, str) or not staging_dir \
            or any(c in staging_dir for c in '\0\r\n \t') \
            or staging_dir.startswith('-') or staging_dir.startswith('/') \
            or any(_WORKDIR_COMPONENT_RE.fullmatch(part) is None
                   for part in staging_dir.split('/')):
        raise CheckedCError('checked-C staging directory must be a safe '
                            'relative -working-dir word: %r' % (staging_dir,))
    try:
        resolved = (cwd / staging_dir).resolve(strict=True)
    except (OSError, RuntimeError) as error:
        raise CheckedCError('checked-C staging directory unreadable: %s' % (error,)) from error
    if resolved != cwd_resolved \
            and cwd_resolved not in resolved.parents:
        raise CheckedCError('checked-C staging directory escapes the '
                            'invocation tree: %r' % (staging_dir,))
    return resolved


def _hash_staged_source(name: str, root: Path | None = None) -> str:
    """SHA-256 of one manifest-declared staged file in the staging root.

    Regular files read directly. A staged symlink (actual upstream
    staging preserves links) rides only when its fully resolved target
    stays inside the resolved staging tree and is a bounded regular
    file; dangling/looping/escaping links, directories, FIFOs and
    other special files refuse before any content is read. The stream
    is opened non-blocking/no-follow and capped at MAX_SOURCE_BYTES
    counted bytes, with the opened inode rechecked against the stat.
    """
    root_resolved = _staging_root(None) if root is None else root
    entry = root_resolved / name
    try:
        info = entry.lstat()
    except OSError as error:
        raise CheckedCError('checked-C staged source unreadable: %s' % (error,)) from error
    open_path = entry
    if stat.S_ISLNK(info.st_mode):
        try:
            target = entry.resolve(strict=True)
            target.relative_to(root_resolved)
            info = target.stat()
        except (OSError, RuntimeError, ValueError) as error:
            raise CheckedCError('checked-C staged symlink escapes the staging '
                                'tree or dangles: %s' % (name,)) from error
        open_path = target
    elif not stat.S_ISREG(info.st_mode):
        raise CheckedCError('checked-C staged source is not a bounded '
                            'regular file: %s' % (name,))
    if not stat.S_ISREG(info.st_mode) or info.st_size > MAX_SOURCE_BYTES:
        raise CheckedCError('checked-C staged source is not a bounded '
                            'regular file: %s' % (name,))
    flags = os.O_RDONLY | getattr(os, 'O_NONBLOCK', 0) \
        | getattr(os, 'O_NOFOLLOW', 0) | getattr(os, 'O_CLOEXEC', 0)
    try:
        fd = os.open(open_path, flags)
    except OSError as error:
        raise CheckedCError('checked-C staged source unreadable: %s' % (error,)) from error
    digest = hashlib.sha256()
    total = 0
    try:
        with os.fdopen(fd, 'rb') as stream:
            opened = os.fstat(stream.fileno())
            if not stat.S_ISREG(opened.st_mode) or opened.st_size > MAX_SOURCE_BYTES \
                    or (opened.st_dev, opened.st_ino) != (info.st_dev, info.st_ino):
                raise CheckedCError('checked-C staged source changed or is not '
                                    'a bounded regular file: %s' % (name,))
            for block in iter(lambda: stream.read(262144), b''):
                total += len(block)
                if total > MAX_SOURCE_BYTES:
                    raise CheckedCError('checked-C staged source exceeds %d '
                                        'bytes: %s' % (MAX_SOURCE_BYTES, name))
                digest.update(block)
            if total != opened.st_size:
                raise CheckedCError('checked-C staged source changed during '
                                    'read: %s' % (name,))
    except CheckedCError:
        raise
    except OSError as error:
        raise CheckedCError('checked-C staged source unreadable: %s' % (error,)) from error
    return digest.hexdigest()


def staging_sources(c_arg: str, declared_names,
                    staging_dir: object = None) -> dict[str, str]:
    """Exact plain name -> SHA-256 for the manifest-declared sources of
    the supplied plain ``.c`` only. Names are never discovered by
    scanning the staging directory: unrelated ``.c``/``.h`` files in
    the staging root are not read, listed or matched. The declared
    set must carry exactly the supplied ``.c`` as its sole ``.c``.
    ``staging_dir`` is the effective ``-working-dir`` word (see
    :func:`_staging_root`); ``None`` stages at the cwd root."""
    plain = _plain_c_arg(c_arg)
    if isinstance(declared_names, (str, bytes)):
        raise CheckedCError('checked-C declared sources must be a name collection')
    try:
        names = tuple(dict.fromkeys(declared_names))
    except TypeError as error:
        raise CheckedCError('checked-C declared sources must be a name collection') from error
    if not names or len(names) > MAX_DECLARED_SOURCES:
        raise CheckedCError('checked-C declared sources out of bounds: %d' % len(names))
    for name in names:
        _plain_source_name(name)
    if [name for name in names if name.endswith('.c')] != [plain]:
        raise CheckedCError('checked-C declared sources must carry exactly '
                            'the supplied .c: %r' % (c_arg,))
    root = _staging_root(staging_dir)
    return {name: _hash_staged_source(name, root) for name in names}


def _bindings_of(row: dict) -> list[str]:
    """Every validated ``<sha256>:<symbol>:<signature>`` binding of one
    library row, sorted by symbol (deterministic). Each binding is
    fully validated; a row outside 1..MAX_SYMBOLS refuses."""
    symbols = row['symbols']
    if not isinstance(symbols, dict) or not 1 <= len(symbols) <= MAX_SYMBOLS:
        raise CheckedCError('checked-C library must carry 1..%d distinct '
                            'symbols' % MAX_SYMBOLS)
    bindings = []
    for symbol in sorted(symbols):
        binding = '%s:%s:%s' % (row['sha256'], symbol, symbols[symbol])
        validate_binding(binding)
        bindings.append(binding)
    return bindings


def _binding_of(row: dict) -> str:
    """The sole binding of a one-symbol row (singular door, preserved).
    A multi-symbol row refuses here rather than silently picking one
    symbol: callers that must cover every declared symbol use
    :func:`_bindings_of` / :func:`bindings_for_libraries`."""
    bindings = _bindings_of(row)
    if len(bindings) != 1:
        raise CheckedCError(
            'checked-C library carries %d symbols; the singular binding '
            'door requires exactly one (use the plural bindings door)'
            % len(bindings))
    return bindings[0]


def _select_row(libraries: list[dict], staged: Mapping[str, str]) -> dict:
    matches = [row for row in libraries if row['sources'] == dict(staged)]
    if len(matches) != 1:
        raise CheckedCError(
            'checked-C staging matches %d approved fixtures; exactly one required'
            % len(matches))
    return matches[0]


def select_binding(libraries: list[dict], staged: Mapping[str, str]) -> str:
    """The one fixture whose sources equal the staged set exactly."""
    return _binding_of(_select_row(libraries, staged))


def select_bindings(libraries: list[dict], staged: Mapping[str, str]) -> list[str]:
    """Every binding of the one fixture whose sources equal the staged set."""
    return _bindings_of(_select_row(libraries, staged))


def _matching_row(libraries: list[dict], c_arg: str,
                  staging_dir: object = None) -> dict:
    plain = _plain_c_arg(c_arg)
    candidates = [row for row in libraries if plain in row['sources']]
    if not candidates:
        raise CheckedCError('checked-C supplied .c is not a manifest-declared '
                            'companion: %r' % (c_arg,))
    matches = []
    reads = 0
    for row in candidates:
        reads += len(row['sources'])
        if reads > MAX_CANDIDATE_READS:
            raise CheckedCError('checked-C candidate set is unbounded')
        try:
            staged = staging_sources(plain, row['sources'], staging_dir)
        except CheckedCError:
            continue
        if staged == row['sources']:
            matches.append(row)
    if len(matches) != 1:
        raise CheckedCError(
            'checked-C staging matches %d approved fixtures; exactly one required'
            % len(matches))
    return matches[0]


def bindings_for_libraries(libraries: list[dict], c_arg: str,
                           staging_dir: object = None) -> list[str]:
    """Every validated binding for one supplied plain ``.c`` against
    parsed libraries, sorted by symbol. Only fixtures declaring that
    exact ``.c`` are candidates, and only their declared filenames
    are ever read; exactly one candidate must match by strict
    name+SHA-256. ``staging_dir`` scopes the staged reads to the
    effective ``-working-dir`` (see :func:`_staging_root`)."""
    return _bindings_of(_matching_row(libraries, c_arg, staging_dir))


def binding_for_libraries(libraries: list[dict], c_arg: str,
                          staging_dir: object = None) -> str:
    """Validated sole binding for one supplied plain ``.c`` against
    parsed libraries (singular door, preserved): a matched library
    declaring more than one symbol refuses instead of silently
    selecting one (see :func:`bindings_for_libraries`)."""
    return _binding_of(_matching_row(libraries, c_arg, staging_dir))


def bindings_for(c_arg: str, environ: Mapping[str, str],
                 staging_dir: object = None) -> list[str]:
    """Every validated binding for one supplied ``.c`` against the
    pinned index. The plain-token check runs first; a missing index
    env refuses. ``staging_dir`` scopes the staged reads to the
    effective ``-working-dir`` (see :func:`bindings_for_libraries`)."""
    plain = _plain_c_arg(c_arg)
    raw = environ.get(INDEX_ENV, '') if isinstance(environ, Mapping) else ''
    if not raw:
        raise CheckedCError('%s is not set; no checked-C lane without the '
                            'pinned companion index' % INDEX_ENV)
    return bindings_for_libraries(load_index(raw), plain, staging_dir)


def binding_for(c_arg: str, environ: Mapping[str, str],
                staging_dir: object = None) -> str:
    """Validated sole binding for one supplied ``.c`` against the pinned
    index (singular door, preserved). The plain-token check runs
    first; a missing index env refuses (legacy rejection preserved).
    ``staging_dir`` scopes the staged reads to the effective
    ``-working-dir`` (see :func:`binding_for_libraries`)."""
    plain = _plain_c_arg(c_arg)
    raw = environ.get(INDEX_ENV, '') if isinstance(environ, Mapping) else ''
    if not raw:
        raise CheckedCError('%s is not set; no checked-C lane without the '
                            'pinned companion index' % INDEX_ENV)
    return binding_for_libraries(load_index(raw), plain, staging_dir)
