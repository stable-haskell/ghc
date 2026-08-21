#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""GHC 2c2ebfa8 fingerprintStrings (GHC.Internal.Fingerprint).

fingerprintString: each Char as 4 big-endian bytes, then MD5.
fingerprintStrings: MD5 of concatenated 16-byte fingerprints.
Storable Fingerprint is big-endian, so the hex dump is raw MD5 hex.
addOptP prepends, so Cabal `-optP-include` then `-optP<path>` hashes
as [path, "-include"].
"""
from __future__ import annotations

import hashlib


def fingerprint_string(s: str) -> bytes:
    buf = bytearray()
    for c in s:
        w32 = ord(c)
        buf.extend(
            [
                (w32 >> 24) & 0xFF,
                (w32 >> 16) & 0xFF,
                (w32 >> 8) & 0xFF,
                w32 & 0xFF,
            ]
        )
    return hashlib.md5(bytes(buf)).digest()


def fingerprint_strings(ss: list[str]) -> str:
    return hashlib.md5(b"".join(fingerprint_string(s) for s in ss)).hexdigest()


def cabal_optp_fingerprint(macros_path: str) -> str:
    """Cabal Dummy `-optP-include` + `-optP<path>` after addOptP prepends."""
    return fingerprint_strings([macros_path, "-include"])
