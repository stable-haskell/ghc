# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""w264-03 triad: `[N of M] Processing` progress parity + XPASS audit.

Live temurin-jar/normal still showed ~118x stderr mismatches from
`[1 of N] Compiling/Processing` progress that survived quiet mode.
Regression: `[1 of 2] Processing ...` lines must strip like the
already-handled Compiling/Linking lines, diagnostics byte-identical
(INV-TEST-003). Positive: CRLF/no-newline Processing, -v1 keeps it,
GHC CLI banner passes through identity. Negative: mid-line/lowercase/
bare `Processing` mentions and real diagnostics never stripped;
progress alone is not a real diagnostic. XPASS: catalog sample ids
in docs/testing/XPASS-AUDIT.md exist and are expect-broken (or, for
overloadedrecflds controls, honestly carry no such marker).
"""
from __future__ import annotations
import importlib.util as _ilu
import json
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


def _load(name, rel):
    spec = _ilu.spec_from_file_location(name, str(ROOT / rel))
    mod = _ilu.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


adapter = _load("w264_adapter", "scripts/ghc_testsuite_compiler_adapter.py")
compat = _load("w264_compat", "scripts/pixel_pkg_and_banner_compat.py")

DIAG = b"T3286.hs:3:7: error: variable not in scope\n"
PROC = (b"[1 of 2] Processing T3286b ( T3286b.hs, /tmp/T3286b.o )\n"
        b"[2 of 2] Processing T3286 ( T3286.hs, /tmp/T3286.o )\n")


class Regression(unittest.TestCase):
    def test_processing_progress_strips_quiet(self):
        self.assertEqual(adapter.strip_make_progress(PROC), b"")
        self.assertEqual(
            adapter.forward_compiler_stderr(PROC + DIAG), DIAG)

    def test_mixed_compiling_processing_linking(self):
        mixed = (b"[1 of 3] Compiling A ( A.hs, A.o )\n"
                 b"[2 of 3] Processing B ( B.hs, B.o )\n"
                 b"[3 of 3] Linking T\n" + DIAG)
        self.assertEqual(adapter.strip_make_progress(mixed), DIAG)


class Positive(unittest.TestCase):
    def test_crlf_and_no_trailing_newline(self):
        self.assertEqual(adapter.strip_make_progress(
            b"[1 of 1] Processing A ( A.hs, A.o )\r\n"), b"")
        self.assertEqual(adapter.strip_make_progress(
            b"[1 of 1] Processing A ( A.hs, A.o )"), b"")

    def test_verbose_keeps_processing(self):
        self.assertEqual(
            adapter.forward_compiler_stderr(PROC, keep_progress=True), PROC)

    def test_cli_banner_passthrough_identity(self):
        banner = compat.unknown_flag_banner("--frobnicate").encode() + b"\n"
        self.assertEqual(compat.passthrough_stderr(banner), banner)
        self.assertTrue(compat.is_real_ghc_diagnostic(banner))


class Negative(unittest.TestCase):
    def test_near_miss_processing_preserved(self):
        for blob in (b"see [1 of 2] Processing A in the log\n",
                     b"[1 of 2] processing A ( A.hs, A.o )\n",
                     b"Processing Main.hs\n",
                     b"[x of 2] Processing A ( A.hs )\n",
                     b"A.hs:1:1: error: saw [1 of 2] Processing\n"):
            self.assertEqual(adapter.strip_make_progress(blob), blob, blob)

    def test_progress_not_real_diagnostic_but_diag_is(self):
        self.assertFalse(compat.is_real_ghc_diagnostic(PROC))
        self.assertTrue(compat.is_real_ghc_diagnostic(DIAG))
        # Diagnostic survives even adjacent to stripped progress.
        self.assertEqual(adapter.forward_compiler_stderr(PROC + DIAG), DIAG)


class XpassAudit(unittest.TestCase):
    def test_audit_doc_lists_20_catalog_tests(self):
        doc = (ROOT / "docs/testing/XPASS-AUDIT.md").read_text()
        catalog = {t["id"]: t for t in
                   json.loads((ROOT / "docs/testing/testsuite-catalog.json")
                              .read_text())["tests"]}
        # Every catalog id named as `| id |` row in the doc.
        named = [cid for cid in catalog if f"| {cid} |" in doc]
        self.assertEqual(len(named), 20, named)
        for cid in named:
            if cid.startswith("overloadedrecflds"):
                continue  # negative controls: no expect marker (see doc)
            t = catalog[cid]
            self.assertTrue(t.get("xb") or any(
                g.startswith("expect_") for g in (t.get("g") or [])), cid)


if __name__ == "__main__":
    unittest.main()
