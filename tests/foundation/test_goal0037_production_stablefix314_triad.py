#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 stablefix314 (T4442): genuine ByteArray StablePtr# writes
expose exactly the 8 little-endian ptr.id bytes in their cell and
preserve registered identity, even on the pure (unpinned) profile.

Regression: the old expectations required genuine ByteArray writes to
leave every byte untouched (all-0x5a / all-zero loops over the written
cells), which fails once the token bytes land; the updated checks keep
their labels but require tokenLe(cell, id) plus every neighbor byte
unchanged, aligned and unaligned. Positive (+): pure-profile heap
writes, owner-backed pinned registered writes, and the genuine
racing store after unpin/repin all carry the exact token with
unchanged neighbors and load the identical carrier. Negative (-):
bulk installs still store no bytes (all-0x5a clean loop, before any
genuine write), the OffAddr lane exposes no token, bulk-cell guard
reads still observe zero bytes, stale-after-free and frozen refusals
stay, and inert handling incl. copy-after-repin contents is unchanged.
Source-only: no compiler, JVM, or guest execution.
"""
from __future__ import annotations
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PTR = ROOT / "jvm/rts/test/ghcjvm/rts/StablePtrCellCheck.java"
WORD = ROOT / "jvm/rts/test/ghcjvm/rts/StableWord253Check.java"


def region(src: str, start: str, end: str) -> str:
    return src[src.index(start):src.index(end)]


class Stablefix314TriadTest(unittest.TestCase):
    def test_regression_genuine_writes_expose_token(self):
        ptr = PTR.read_text(encoding="utf-8")
        self.assertIn("(byte) (id >>> (8 * i))", ptr)
        body = region(ptr, "private static void bytesUntouched()",
                      "private static void roundtripsByteArray()")
        for needle in (
            "StablePtrCells.writeStablePtrArray(carrier, 2, d)",
            "tokenLe(carrier, 16, d.id)",
            "tokenLe(carrier, 24, e.id)",
            "bytesOutside(carrier, 16, 32, (byte) 0x5a)",
            '"untouched-writes-clean"',
            "StablePtrCells.writeWord8ArrayAsStablePtr(unaligned, 9, e)",
            "tokenLe(unaligned, 9, e.id)",
            "bytesOutside(unaligned, 9, 17, (byte) 0x5a)",
            '"untouched-unaligned-adjacent-clean"',
        ):
            self.assertIn(needle, body, needle)
        # The token checks follow the writes they pin, under retained labels.
        self.assertLess(body.index("writeStablePtrArray(carrier, 2, d)"),
                        body.index('"untouched-writes-clean"'))
        self.assertLess(body.index("writeWord8ArrayAsStablePtr(unaligned, 9, e)"),
                        body.index('"untouched-unaligned-adjacent-clean"'))

    def test_positive_token_with_identity_pure_and_pinned(self):
        ptr = PTR.read_text(encoding="utf-8")
        for needle in (
            '"carrier-heap-write-registers"',
            '"carrier-heap-writeAt-registers"',
            "tokenLe(heapMutable, 0, value.id)",
            "tokenLe(heapMutable, 8, value.id)",
            "bytesOutside(heapMutable, 0, 16, (byte) 0)",
            '"carrier-refusal-bytes-zero"',
        ):
            self.assertIn(needle, ptr, needle)
        word = WORD.read_text(encoding="utf-8")
        self.assertIn("(byte) (id >>> (8 * i))", word)
        for needle in (
            "tokenLe(pinned, 24, registered.id)",
            '"positive-registered-identical"',
            "loaded == registered",
            "tokenLe(ba, 8, carrier.id)",
            "bytesOutside(ba, 8, 16, (byte) 0)",
            '"racing-genuine-after-repin-identical"',
            "StablePtrCells.readStablePtrArray(ba, 1) == carrier",
        ):
            self.assertIn(needle, word, needle)

    def test_negative_bulk_offaddr_stale_and_inert_unchanged(self):
        ptr = PTR.read_text(encoding="utf-8")
        body = region(ptr, "private static void bytesUntouched()",
                      "private static void roundtripsByteArray()")
        # Raw bulk install still stores no bytes, checked before genuine writes.
        self.assertIn('"untouched-install-clean"', body)
        self.assertIn("carrier.readInt8(i) == (byte) 0x5a", body)
        self.assertLess(body.index('"untouched-install-clean"'),
                        body.index("writeStablePtrArray(carrier, 2, d)"))
        # Backing-owner guard reads over a bulk cell still observe zeros.
        for needle in ('"guard-reads-unqualified"', "pinned.readInt64(8) == 0L",
                       '"stale-ba-read"', '"stale-off-read"',
                       '"carrier-frozen-write"', '"migrate-unregistered-inert"'):
            self.assertIn(needle, ptr, needle)
        # OffAddr lane: no token exposure anywhere in its roundtrips.
        off = region(ptr, "private static void roundtripsOffAddr()",
                     "private static void fp1Agreement()")
        self.assertNotIn("tokenLe", off)
        word = WORD.read_text(encoding="utf-8")
        for needle in (
            '"adversarial-stale-refused"',
            '"adversarial-frozen-write-refused"',
            '"adversarial-offaddr-write-refused"',
            '"racing-genuine-stale-after-free"',
            # Inert copy-after-repin contents stay byte-exact as before.
            '"racing-inert-store-not-lost"',
            "ba.readInt64(0) == bits",
            '"racing-inert-owner-bits"',
            "owner.getLong(0) == bits",
            '"regression-7b-mutable-unpinned-to-pinned"',
            '"positive-live-id-bits-preserved"',
        ):
            self.assertIn(needle, word, needle)


if __name__ == "__main__":
    unittest.main()
