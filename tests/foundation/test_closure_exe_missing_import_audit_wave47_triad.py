#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Wave47 triad: exe-ghc missing-import refusals stay unclassified.

Regression: ``audit_refusals`` attributed an exe-lane
``ghc: refusing: production-rts: unknown import (unit, module, name)``
line to the first sorted document whose stem/module was a substring of
the reason. That tuple names the *missing provider*, never the
importer/refuser, so prefix matches (``Data.Text`` inside
``Data.Text.Lazy.IO``) blamed an innocent watched module, and the
``closureCoverage`` suffix (``... unsupported shape``) mislabelled the
category ``unsupported``.
Positive (+): exact Java-line attribution, clean audits, exact-stem
exe attributions for non-import refusals, and both actual
``unknown import`` message shapes stay recorded as ``missing-binding``.
Negative (-): a missing provider naming a present/watched module is
still never attributed to it, malformed providers fail closed to the
unclassified bucket under the strict gate, and known unwatched
Java-line refusals remain tolerated. No test names are hardcoded in
the implementation; only the compiler's documented message is used.
"""
from __future__ import annotations

import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure_jar as jar  # noqa: E402

COVERAGE = ("production closure lowering: see the failing node "
            "for the unsupported shape")
MISSING_LAZY = (
    'ghc: refusing: production-rts: unknown import '
    '("text-2.1.3","Data.Text.Lazy.IO","readFile1") '
    f'in precompiled archive ({COVERAGE})')
MISSING_STRICT = (
    'ghc: refusing: production-rts: unknown import '
    '("text-2.1.3","Data.Text.IO","readFile1") '
    f'({COVERAGE})')
DOCS = [
    Path("text-2.1.3_Data.Text.jstg.json"),
    Path("text-2.1.3_Data.Text.Lazy.IO.jstg.json"),
    Path("text-2.1.3_Data.Text.Encoding.jstg.json"),
    Path("Data.Fixed.jstg.json"),
]


class ExeMissingImportAuditTriad(unittest.TestCase):
    def test_regression_missing_provider_not_attributed_to_prefix_module(self):
        audit = jar.audit_refusals(MISSING_LAZY, DOCS)
        self.assertEqual(audit["total_refusals"], 1)
        self.assertEqual(
            audit["modules"]["text-2.1.3_Data.Text"]["refusals"], [])
        self.assertEqual(
            audit["modules"]["text-2.1.3_Data.Text.Lazy.IO"]["refusals"], [])
        self.assertEqual(audit["watched_refusals"]["text"], 0)
        bucket = audit["modules"]["ghc-refusing"]
        self.assertEqual(bucket["watched"], None)
        refusal = bucket["refusals"][0]
        self.assertEqual(refusal["binding"], "refusing")
        self.assertEqual(refusal["category"], "missing-binding")
        self.assertEqual(
            refusal["reason"], MISSING_LAZY.removeprefix("ghc: refusing: "))
        self.assertEqual(audit["refusal_class"], "unclassified-refusals")
        self.assertIn("unclassified-refusals",
                      jar.refusal_audit_summary(audit))

    def test_positive_both_unknown_import_shapes_recorded_unclassified(self):
        audit = jar.audit_refusals(MISSING_STRICT, DOCS)
        self.assertEqual(audit["total_refusals"], 1)
        refusal = audit["modules"]["ghc-refusing"]["refusals"][0]
        self.assertEqual(refusal["category"], "missing-binding")
        for entry in audit["modules"].values():
            if entry["module"] != "ghc-refusing":
                self.assertEqual(entry["refusals"], [])

    def test_positive_exact_evidence_attribution_preserved(self):
        java = jar.audit_refusals(
            "ghc-jvm-compiler: Data.Text.Encoding: refused "
            "Data.Text.Encoding.encodeUtf8: unsupported shape", DOCS)
        self.assertEqual(java["watched_refusals"]["text"], 1)
        self.assertEqual(java["refusal_class"], "watched-refusals")
        dup = jar.audit_refusals(
            "ghc: refusing: duplicate boot input /x/Data.Fixed.jstg.json",
            DOCS)
        self.assertEqual(
            dup["modules"]["Data.Fixed"]["refusals"][0]["binding"], "refusing")
        self.assertEqual(dup["refusal_class"], "known-refusals")
        self.assertEqual(jar.audit_refusals("", DOCS)["refusal_class"],
                         "zero-refusal")

    def test_negative_unclassified_refuses_under_strict_gate_only(self):
        audit = jar.audit_refusals(MISSING_LAZY, DOCS)
        self.assertTrue(jar.zero_refusal_refuses(audit, strict=True))
        self.assertFalse(jar.zero_refusal_refuses(audit, strict=False))
        known = jar.audit_refusals(
            "ghc-jvm-compiler: Data.Fixed: refused Data.Fixed.floor: "
            "opaque refusal", DOCS)
        self.assertEqual(known["refusal_class"], "known-refusals")
        self.assertFalse(jar.zero_refusal_refuses(known, strict=True))

    def test_negative_unknown_provider_never_dropped_or_misattributed(self):
        line = ('ghc: refusing: production-rts: unknown import '
                '("text-2.1.3","Data.Text.Encoding","encodeUtf8") '
                f'({COVERAGE})')
        audit = jar.audit_refusals(line + "\njunk line", DOCS)
        self.assertEqual(audit["total_refusals"], 1)
        self.assertEqual(audit["watched_refusals"]["text"], 0)
        self.assertEqual(
            audit["modules"]["text-2.1.3_Data.Text.Encoding"]["refusals"], [])
        self.assertTrue(jar.zero_refusal_refuses(audit, strict=True))


if __name__ == "__main__":
    unittest.main()
