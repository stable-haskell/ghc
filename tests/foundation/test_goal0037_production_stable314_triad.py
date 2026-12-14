#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 stable314: T4442 genuine StablePtr# bytes on ByteArray#.

Regression: upstream primops/should_run/T4442.hs fills a 24-byte array
with 0x34, writes a genuine StablePtr# via writeWord8ArrayAsStablePtr#
at offsets 0..16, and reads plain Word8 bytes back mutable and frozen;
the genuine ByteArray store registered the carrier but stored no
payload bytes in the pure profile, so the byte pattern stayed filler.
Positive (+): genuine element/Word8As writes store exact ptr.id bits
(pinned and unpinned, any offset) and publish the identical checked
carrier; inert round trips and exact-offset de-registration preserved.
Negative (-): no byte mutation before any refusal (closed, read-only,
span, F-A2, partial overlap, strict requireCarrier), fake byte copies
of a live id never resolve (no raw id authority), and the bulk
installer plus OffAddr writers keep their bytes-untouched pure
profile (allowUserFfi behavior preserved).
Source-only: no compiler, JVM, or guest execution.
"""
from __future__ import annotations
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CELLS = ROOT / "jvm/rts/src/ghcjvm/rts/StablePtrCells.java"
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/Stable314Check.java"


def region(src: str, start: str, end: str) -> str:
    return src[src.index(start):src.index(end)]


class Stable314TriadTest(unittest.TestCase):
    def test_regression_t4442_offsets_0_to_16(self):
        check = CHECK.read_text(encoding="utf-8")
        for needle in (
            "regressionT4442",
            "for (int off = 0; off <= 16; off++)",
            "filled(24, (byte) 0x34, false)",
            "writeWord8ArrayAsStablePtr(arr, off, ptr)",
            "arr.readInt64(off) == ptr.id",
            "readWord8ArrayAsStablePtr(arr, off) == ptr",
            "indexWord8ArrayAsStablePtr(frozen, off) == ptr",
            "frozen.readInt64(off) == ptr.id",
            "public static void main",
        ):
            self.assertIn(needle, check, needle)
        src = CELLS.read_text(encoding="utf-8")
        self.assertIn("Note [T4442 StablePtr# bytes on ByteArray#]", src)
        ba = region(src, "private static void storeByteArrayCell",
                    "private static long elementOffset")
        self.assertIn("storeCell(owner, at, value, op, true)", ba)
        # Pin taken before any owner snapshot/store: Pin -> owner order.
        self.assertLess(ba.index("synchronized (ba.pinMonitor())"),
                        ba.index("storeCell(owner, at, value, op, true)"))

    def test_positive_id_bytes_and_identical_carrier(self):
        src = CELLS.read_text(encoding="utf-8")
        store = region(src, "private static void storeCell(",
                       "private static void spanCell(")
        self.assertIn("boolean storeIdBytes", store)
        self.assertIn("if (storeIdBytes) {\n        owner.setLong(at, ptr.id);", store)
        # Checked carrier is validated before its id bytes are stored,
        # and the identical carrier publishes right after the store.
        self.assertLess(store.index("StablePtrOps.requireCarrier(value)"),
                        store.index("owner.setLong(at, ptr.id)"))
        self.assertLess(store.index("owner.setLong(at, ptr.id)"),
                        store.index("owner.setLiftedCells(table)"))
        check = CHECK.read_text(encoding="utf-8")
        for needle in (
            "positive-element-unpinned-bytes-and-identity",
            "positive-element-pinned-at-birth-bytes-and-identity",
            "positive-word8as-owner-backed-bytes",
            "owner.getLong(3) == ptr.id",
            "positive-exact-replacement-bytes-and-identity",
            "positive-inert-bits-preserved",
            "positive-inert-deregisters-exact-offset",
        ):
            self.assertIn(needle, check, needle)

    def test_negative_refusals_before_bytes_and_no_raw_authority(self):
        src = CELLS.read_text(encoding="utf-8")
        store = region(src, "private static void storeCell(",
                       "private static void spanCell(")
        stored = store.index("owner.setLong(at, ptr.id)")
        for refusal in (
            "owner.isClosed()",
            "faultReadOnlyStore(op)",
            "spanCell(owner, at, op)",
            "refuseF2Overlap(op, owner.pointerCells(), at)",
            "refuseLiftedPartialOverlap(op, current.cells(), at)",
            "StablePtrOps.requireCarrier(value)",
        ):
            self.assertLess(store.index(refusal), stored, refusal)
        self.assertNotIn("getById", store)
        self.assertNotIn("findPtr", store)
        # Bulk installer unchanged: still stores no payload bytes.
        bulk = region(src, "static void installStablePtrCells",
                      "private static boolean useRawWords")
        self.assertNotIn("setLong", bulk)
        # OffAddr writers unchanged: id bytes only under allowUserFfi.
        off = region(src, "public static Object indexStablePtrOffAddr",
                     "private static Object loadCell")
        self.assertIn('storeCell(owner, at, value, "writeStablePtrOffAddr#", useRawWords())', off)
        self.assertIn('storeCell(owner, at, value, "writeWord8OffAddrAsStablePtr#", useRawWords())', off)
        self.assertNotIn("storeCell(owner, at, value, op, true)", off)
        # ByteArray loads never resolve stored bits to a carrier.
        load = region(src, "private static Object loadByteArrayCell",
                      "private static void storeByteArrayCell")
        self.assertNotIn("getById", load)
        self.assertIn("return loadCell(owner, at, op);", load)
        self.assertIn("new InertStablePtrWord(owner.getLong(at))", load)
        check = CHECK.read_text(encoding="utf-8")
        for needle in (
            "adversarial-frozen-write-refused",
            "adversarial-span-write-refused",
            "adversarial-impostor-refused",
            "adversarial-partial-overlap-refused",
            "adversarial-fa2-overlap-refused",
            "adversarial-readonly-offaddr-refused",
            "adversarial-closed-owner-refused",
            "adversarial-fake-copy-not-carrier",
            "adversarial-fake-copy-deref-refused",
            "adversarial-fake-copy-unaligned-not-carrier",
        ):
            self.assertIn(needle, check, needle)


if __name__ == "__main__":
    unittest.main()
