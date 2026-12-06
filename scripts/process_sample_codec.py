# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Lossless command dictionaries for persisted process-sample JSON rows.

This module performs no observation or IO. Guard decisions must continue to
use their full current process tables, not encoded rows. Callers own one state
per log and thread the returned state through successive calls::

    state = new_state()
    encoded, state = encode_sample(full_sample, state)

Version 1 appends ``_process_sample_codec: 1`` to each encoded row. A command
is written in full on the first occurrence of (pid, start), or when it changes.
Otherwise its field is replaced, in place, by ``_command_ref: <sha256>``.
Only the latest command for each exact identity is referenced. Decoding accepts
legacy full rows too, seeding the same dictionary; it never guesses a command.

All other fields and mapping/list order are preserved. Reserved-name collisions
refuse rather than discard fields. Commands are exact Python strings: no
normalization, truncation, or whitespace changes. Hashing uses UTF-8 with
surrogatepass so even escaped lone-surrogate JSON strings round-trip. This
preserves the supplied command, not bytes already lost by the observer's own
decoding. Original JSON whitespace/escape spellings are not a wire guarantee.

State is a caller-owned mapping from (positive integer pid, nonempty birth
string) to its last full command. Helpers return fresh dictionaries and do not
mutate inputs. State grows with distinct identities in that bounded log; the
caller retains its existing row/byte/resource caps. Unrelated nested metadata
is retained as supplied, not recursively copied or interpreted.
"""

from __future__ import annotations

import hashlib
from collections.abc import Mapping
from typing import Any

_VERSION_KEY = "_process_sample_codec"
_REFERENCE_KEY = "_command_ref"
_VERSION = 1

# Note [B3 codec hoisted scans]: hex-digit membership is O(1) via
# _HEX_DIGITS_SET instead of rescanning the 16-char literal per digest char,
# and sha256 digests are cached per encode/decode call so a repeated command
# hashes once per sample instead of once per row (O(N) total).
_HEX_DIGITS_SET = frozenset("0123456789abcdef")

Identity = tuple[int, str]
CodecState = dict[Identity, str]


class SampleCodecError(ValueError):
    """Malformed evidence or an unresolvable command reference."""


def new_state() -> CodecState:
    """Create an empty dictionary for one independent persisted log."""
    return {}


def _identity(pid: Any, start: Any) -> Identity:
    if type(pid) is not int or pid <= 0:
        raise SampleCodecError("process identity requires a positive integer pid")
    if not isinstance(start, str) or not start or not start.strip() or "\0" in start:
        raise SampleCodecError("process identity requires a nonempty NUL-free birth string")
    return pid, start


def _state_copy(state: Mapping[Identity, str]) -> CodecState:
    if not isinstance(state, Mapping):
        raise SampleCodecError("codec state must be a mapping")
    result = {}
    for key, command in state.items():
        if not isinstance(key, tuple) or len(key) != 2:
            raise SampleCodecError("invalid codec state identity")
        ident = _identity(*key)
        if not isinstance(command, str):
            raise SampleCodecError("codec state command must be a string")
        result[ident] = command
    return result


def _object(value: Any, role: str) -> dict[str, Any]:
    if not isinstance(value, dict) or any(not isinstance(key, str) for key in value):
        raise SampleCodecError(role + " must be an object with string keys")
    return value


def _sample(sample: Any) -> dict[str, Any]:
    row = _object(sample, "sample")
    if not isinstance(row.get("processes"), list):
        raise SampleCodecError("sample processes must be an array")
    return row


def _digest(command: str) -> str:
    return hashlib.sha256(command.encode("utf-8", errors="surrogatepass")).hexdigest()


def encode_sample(sample: dict[str, Any], state: Mapping[Identity, str]) -> tuple[dict[str, Any], CodecState]:
    """Encode one full sample; reject collisions, leaving both inputs intact."""
    row = _sample(sample)
    if _VERSION_KEY in row:
        raise SampleCodecError("reserved sample version field already present")
    bindings = _state_copy(state)
    processes = []
    # Note [B3 codec encode single pass]: one bindings.get per row (not a
    # membership test plus a fetch) and one sha256 per distinct command per
    # sample via digest_cache; encoded rows keep mapping/list order.
    digest_cache: dict[str, str] = {}
    for value in row["processes"]:
        process = _object(value, "process")
        ident = _identity(process.get("pid"), process.get("start"))
        if _REFERENCE_KEY in process:
            raise SampleCodecError("reserved command reference field already present")
        command = process.get("command")
        if not isinstance(command, str):
            raise SampleCodecError("full process command must be a string")
        if bindings.get(ident) == command:
            try:
                digest = digest_cache[command]
            except KeyError:
                digest = digest_cache[command] = _digest(command)
            encoded = {(_REFERENCE_KEY if key == "command" else key):
                       (digest if key == "command" else item)
                       for key, item in process.items()}
        else:
            encoded = dict(process)
        processes.append(encoded)
        bindings[ident] = command
    encoded_row = {key: processes if key == "processes" else item for key, item in row.items()}
    encoded_row[_VERSION_KEY] = _VERSION
    return encoded_row, bindings


def decode_sample(sample: dict[str, Any], state: Mapping[Identity, str]) -> tuple[dict[str, Any], CodecState]:
    """Decode a versioned or legacy full row, refusing missing/mismatched refs."""
    row = _sample(sample)
    versioned = _VERSION_KEY in row
    if versioned and (type(row[_VERSION_KEY]) is not int or row[_VERSION_KEY] != _VERSION):
        raise SampleCodecError("unknown process sample codec version")
    bindings = _state_copy(state)
    processes = []
    # Note [B3 codec decode single pass]: digest validation is one O(64)
    # set-membership scan and the expected-digest hash is computed once per
    # distinct command per sample via digest_cache.
    digest_cache: dict[str, str] = {}
    for value in row["processes"]:
        process = _object(value, "process")
        ident = _identity(process.get("pid"), process.get("start"))
        reference = versioned and _REFERENCE_KEY in process
        if reference:
            if "command" in process:
                raise SampleCodecError("process has both full command and reference")
            digest = process[_REFERENCE_KEY]
            if (not isinstance(digest, str) or len(digest) != 64
                    or any(char not in _HEX_DIGITS_SET for char in digest)):
                raise SampleCodecError("invalid command reference hash")
            try:
                command = bindings[ident]
            except KeyError:
                raise SampleCodecError(
                    "dangling command reference for process identity") from None
            try:
                expected = digest_cache[command]
            except KeyError:
                expected = digest_cache[command] = _digest(command)
            if digest != expected:
                raise SampleCodecError("command reference hash does not match identity dictionary")
            decoded = {("command" if key == _REFERENCE_KEY else key):
                       (command if key == _REFERENCE_KEY else item)
                       for key, item in process.items()}
        else:
            command = process.get("command")
            if not isinstance(command, str):
                raise SampleCodecError("full process command must be a string")
            decoded = dict(process)
        processes.append(decoded)
        bindings[ident] = command
    return ({key: processes if key == "processes" else item for key, item in row.items()
             if not (versioned and key == _VERSION_KEY)}, bindings)
