#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 stable253: inert StablePtr# words on ByteArray# only.

Regression: upstream codeGen/should_run/CheckBoundsOK.hs fills arrays
with repeated 0x7b and moves StablePtr# words mutable-unpinned ->
pinned and frozen -> mutable-unpinned; the check file carries that
exact flow and it refused as unregistered/unpinned before this slice.
Positive (+): all 64 bits (zero and arbitrary patterns) survive
element/Word8As roundtrips across pinned/unpinned/frozen carriers, a
live-id bit pattern stays inert, and registered cells keep identity.
Negative (-): the inert helpers never resolve ids or consult the FFI
flag, frozen/mutable kind and logical-span refusals stay strict, and
the OffAddr lane names no inert word and stays strict.
Source-only: no compiler, JVM, or guest execution.
"""
from __future__ import annotations
import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CELLS = ROOT / "jvm/rts/src/ghcjvm/rts/StablePtrCells.java"
OPS = ROOT / "jvm/rts/src/ghcjvm/rts/StablePtrOps.java"
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/StableWord253Check.java"
BYTEARRAY_OPS = (
    "indexStablePtrArray", "readStablePtrArray", "writeStablePtrArray",
    "indexWord8ArrayAsStablePtr", "readWord8ArrayAsStablePtr",
    "writeWord8ArrayAsStablePtr",
)


def inert_region(src: str) -> str:
    start = src.index("private static Object loadByteArrayCell")
    end = src.index("public static Object indexStablePtrOffAddr")
    return src[start:end]


def offaddr_region(src: str) -> str:
    start = src.index("public static Object indexStablePtrOffAddr")
    end = src.index("private static Object loadCell")
    return src[start:end]


class Stable253TriadTest(unittest.TestCase):
    def test_regression_checkboundsok_7b_flow(self):
        check = CHECK.read_text(encoding="utf-8")
        self.assertIn("0x7b7b7b7b7b7b7b7b", check)
        self.assertIn("regressionCheckBoundsOK", check)
        for needle in (
            "readStablePtrArray(arrU, 1)",
            "writeStablePtrArray(arrP, 1, word)",
            "indexStablePtrArray(frozen, 2)",
            "writeStablePtrArray(arrU2, 2, frozenWord)",
            "readWord8ArrayAsStablePtr(arrU, 3)",
            "writeWord8ArrayAsStablePtr(arrP, 5, atWord)",
            "indexWord8ArrayAsStablePtr(frozen, 7)",
            "writeWord8ArrayAsStablePtr(arrU2, 7, frozenAt)",
        ):
            self.assertIn(needle, check, needle)
        # The six ByteArray entries keep the raw lane first, then inert dispatch.
        src = CELLS.read_text(encoding="utf-8")
        for name in BYTEARRAY_OPS:
            body = src.split(f"public static Object {name}(", 1)[-1]
            body = body.split("\n  }", 1)[0] if "Object" in name else body
            self.assertIn("useRawWords()", src.split(f" {name}(", 1)[1].split("\n  }", 1)[0], name)

    def test_positive_inert_wrapper_and_roundtrips(self):
        src = CELLS.read_text(encoding="utf-8")
        block = re.search(
            r"private static final class InertStablePtrWord \{(.*?)\n  \}",
            src, re.S)
        self.assertIsNotNone(block, "private inert wrapper missing")
        fields = re.sub(r"//.*", "", block.group(1))
        fields = re.sub(r"/\*.*?\*/", "", fields, flags=re.S)
        # Only the 64 preserved bits: no referent reference, hence no root.
        self.assertIn("final long bits;", fields)
        self.assertNotIn("Object", fields)
        self.assertNotIn("StablePtr", fields.replace("InertStablePtrWord", ""))
        region = inert_region(src)
        self.assertIn("new InertStablePtrWord(ba.readInt64((int) at))", region)
        self.assertIn("new InertStablePtrWord(owner.getLong(at))", region)
        self.assertIn("ba.writeInt64((int) at, inert.bits)", region)
        self.assertIn("owner.setLong(at, inert.bits)", region)
        self.assertIn("return loadCell(owner, at, op);", region)
        # Snapshot, span, lookup and access run under the Pin monitor
        # (load + store), before the owner snapshot: Pin -> owner order.
        self.assertEqual(region.count("synchronized (ba.pinMonitor())"), 2)
        self.assertLess(region.index("synchronized (ba.pinMonitor())"),
                        region.index("ba.nativeSegment()"))
        check = CHECK.read_text(encoding="utf-8")
        for needle in (
            "0x0123456789abcdefL",
            "positive-zero-bits-preserved",
            "positive-live-id-collision-not-carrier",
            "positive-live-id-bits-preserved",
            "positive-registered-identical",
            "public static void main",
        ):
            self.assertIn(needle, check, needle)

    def test_negative_no_id_resolution_or_ffi_shortcut(self):
        src = CELLS.read_text(encoding="utf-8")
        region = inert_region(src)
        self.assertNotIn("getById", region)
        self.assertNotIn("allowUserFfi", region)
        self.assertNotIn("RUNTIME.contains", region)
        # Kind discipline and strict logical span stay in the inert lane.
        self.assertIn("on frozen ByteArray", src)
        self.assertIn("on mutable ByteArray", src)
        self.assertIn("spanLogical(ba, at, op);", region)
        # Registered identity/stale semantics still flow through loadCell,
        # and StablePtrOps has no inert lane: deref/free/equal refuse it.
        self.assertIn("stale StablePtr", src)
        ops = OPS.read_text(encoding="utf-8")
        self.assertNotIn("InertStablePtrWord", ops)
        self.assertIn("requireRuntimePtr", ops)
        # OffAddr lane unchanged and strict: no inert words there.
        off = offaddr_region(src)
        self.assertNotIn("InertStablePtrWord", off)
        self.assertIn("return loadCell(owner, at,", off)
        self.assertIn("storeCell(owner, at, value,", off)
        self.assertNotIn("pinMonitor", off)
        check = CHECK.read_text(encoding="utf-8")
        for needle in (
            "adversarialRefusals",
            "adversarial-frozen-write-refused",
            "adversarial-span-word8as-refused",
            "adversarial-overflow-index-refused",
            "adversarial-partial-overlap-write-refused",
            "adversarial-stale-refused",
            "adversarial-offaddr-load-refused",
            "adversarial-offaddr-write-refused",
            "racingInertStoreVsUnpin",
            "racing-genuine-store-blocked-on-owner",
            "racing-inert-store-not-lost",
            "racing-genuine-after-repin-identical",
        ):
            self.assertIn(needle, check, needle)
        self.assertNotIn("Thread.sleep", check)
        # Regression: owner held before store.start() in both racing lanes,
        # so Pin->owner stores block deterministically (no TERMINATED race).
        for m in ("racingInertStoreVsUnpin", "racingGenuineStoreVsUnpin"):
            b = check[check.index(m):check.index(m) + 2000]
            self.assertLess(b.index("synchronized (owner)"), b.index("store.start()"), m)


if __name__ == "__main__":
    unittest.main()
