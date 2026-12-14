#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 ops316 W277: strict StablePtr provenance in StablePtrOps.

Regression: in the pure profile Addr.pure(live id) and boxed
Long(live id) resolved through the Unlifted word lane, and a forged
same-id carrier with copied edges passed requireOwned — bare words
and look-alike objects could deref/equal/free a live pointer.
Positive (+): the identical runtime-registered carrier (unlifted)
and a registered lifted cell pass pure; under explicit
ghcjvm.allowUserFfi=true the legacy pure-Addr/Long id exchange
resolves valid live ids to the identical carrier only.
Negative (-): stale, forged same-id, inert, null, unknown, and
invalid-edge carriers refuse with consistent non-carrier /
not-owned / stale diagnostics on deRef/equal/free/requireCarrier;
ByteArray backing-token id bits are data, never authority.
Source-only: no compiler, JVM, or guest execution.
"""
from __future__ import annotations
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
OPS = ROOT / "jvm/rts/src/ghcjvm/rts/StablePtrOps.java"
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/StableOps316Check.java"


def region(src: str, start: str, end: str) -> str:
    return src[src.index(start):src.index(end)]


def resolver(src: str) -> str:
    return region(src, "private static StableTable.StablePtr requireRuntimePtr",
                  "private static StableTable.StablePtr faultNonCarrier")


class Ops316TriadTest(unittest.TestCase):
    def test_regression_bare_live_words_refused_pure(self):
        check = CHECK.read_text(encoding="utf-8")
        for needle in (
            "regressionBareWordsRefusedPure",
            "Addr.pure(live.id)",
            "Long.valueOf(live.id)",
            "regression-addr-pure-deref-refused",
            "regression-long-free-refused",
            "regression-genuine-still-live",
        ):
            self.assertIn(needle, check, needle)
        body = resolver(OPS.read_text(encoding="utf-8"))
        # The object lane returns before any profile probe or table
        # lookup by word: pure Addr.pure/Long words never resolve.
        self.assertLess(body.index("Boolean.getBoolean"),
                        body.index("getById(word)"))
        self.assertLess(body.index("instanceof StableTable.StablePtr"),
                        body.index("Boolean.getBoolean"))
        self.assertNotIn("getById(addr.wordBits())", body)
        # Perf bytecode contracts: no string-concat invokedynamic in
        # the hot resolver body; diagnostics stay in the cold faults.
        self.assertNotIn('"REFUSED', body)

    def test_positive_identity_and_ffi_live_exchange(self):
        src = OPS.read_text(encoding="utf-8")
        self.assertIn("Provenance rule (W277 strict)", src)
        self.assertIn("ByteArray backing token", src)
        body = resolver(src)
        self.assertIn("findPtr(ptr.id)", body)
        self.assertIn("registered == ptr", body)
        self.assertIn('Boolean.getBoolean("ghcjvm.allowUserFfi")', body)
        self.assertIn("carrier instanceof Addr addr && addr.owner == null", body)
        self.assertLess(body.index("addr.owner == null"),
                        body.index("addr.wordBits()"))
        check = CHECK.read_text(encoding="utf-8")
        for needle in (
            "positive-unlifted-deref",
            "positive-unlifted-require-identical",
            "positive-registered-cell-identical",
            "positive-registered-cell-free",
            "positive-ffi-addr-pure-deref",
            "positive-ffi-long-deref",
            "positive-ffi-require-identical",
            "positive-ffi-long-free",
        ):
            self.assertIn(needle, check, needle)

    def test_negative_consistent_refusals(self):
        src = OPS.read_text(encoding="utf-8")
        # Cold fault seams pinned by the Perf* bytecode contracts stay.
        for needle in (
            "faultNonCarrier(Object carrier)",
            "faultForeign(StableTable.StablePtr ptr)",
            "faultMismatch(StableTable.StablePtr ptr)",
            "faultStale(StableTable.StablePtr ptr)",
            '"REFUSED: stale StablePtr "',
            "not owned by the runtime table",
        ):
            self.assertIn(needle, src, needle)
        stale = region(src, "private static StableTable.StablePtr faultStale",
                       "private static Object faultMismatch")
        self.assertIn("ptr.id", stale)
        check = CHECK.read_text(encoding="utf-8")
        for needle in (
            "adversarial-forged-free-refused",
            "adversarial-forged-genuine-still-live",
            "adversarial-null-edge-refused",
            "adversarial-inert-addr-deref-refused",
            "adversarial-inert-cell-deref-refused",
            "adversarial-null-deref-refused",
            "adversarial-unknown-long-refused",
            "adversarial-stale-equal-refused",
            "adversarial-stale-require-refused",
            "adversarial-ffi-inert-deref-refused",
            "adversarial-ffi-stale-word-refused",
            "adversarial-genuine-unaffected",
        ):
            self.assertIn(needle, check, needle)


if __name__ == "__main__":
    unittest.main()
