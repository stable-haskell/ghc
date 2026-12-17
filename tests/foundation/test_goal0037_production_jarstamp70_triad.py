#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""jarstamp70 triad: production-companion gate in build_testsuite_closure_jar.

Regression: on the real companion exe lane a cold/partial closure
could be reused or rebuilt under a matching digest with no fresh
unified producer stamp, missing required documents, or silently
absent vendored documents. The gate now fails closed before any
reuse/build, naming the exact missing items; no count is asserted.
"""
import sys
import tempfile
import unittest
from unittest.mock import patch
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
sys.path.insert(0, str(Path(__file__).resolve().parent))
import build_testsuite_closure as closure  # noqa: E402
import build_testsuite_closure_jar as jar  # noqa: E402
import closure_fixture72 as fx  # noqa: E402

if __package__:
    from .test_goal0037_production_cedges71_triad import shaped_doc
else:
    from test_goal0037_production_cedges71_triad import shaped_doc

PANIC = "GHC.Internal.Prim.Panic"
MEM = "GHC.Internal.System.Mem"
MONAD = "GHC.Internal.Control.Monad"
FIRST_SPEC = "GHC.Internal.Conc.Bound.jstg.json"  # pinned corpus row 1


class Jarstamp70Triad(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.closure_dir = self.dir / "closure"
        self.closure_dir.mkdir()
        self.libdir = self.dir / "libdir"
        self.libdir.mkdir()
        self.exe = fx.make_version_stub(self.dir / "ghc")
        oracle = self.dir / "pinned-ghc"
        oracle.write_bytes(b"oracle")
        self.enterContext(patch.object(closure, "PINNED_GHC", oracle))
        fingerprint = closure.unified_producer_fingerprint(self.exe, self.libdir)
        self.assertIsNotNone(fingerprint)
        (self.closure_dir / closure.FRONTEND_STAMP_NAME).write_text(
            fingerprint + "\n", encoding="utf-8")
        self.expected = sorted(closure.expected_unified_docs(set()))
        self.assertIn(FIRST_SPEC, self.expected)
        for name in self.expected:
            shaped_doc(self.dir / name)
        (self.closure_dir / closure.FRONTEND_DOCUMENTS_NAME).write_text(
            closure._documents_manifest_text(self.dir, set(self.expected)), encoding="utf-8")
        self.companion = {PANIC}
        self.vendored = [self.dir / f"{MEM}.jstg.json",
                         self.dir / f"{MONAD}.jstg.json", self.dir / f"{PANIC}.jstg.json"]

    def gate(self, present=None, vendored=None, companion=None, exe=None):
        return jar.production_companion_refusals(
            closure_dir=self.closure_dir, exe_path=exe or self.exe,
            boot_docs=[], present_docs=present if present is not None else
            [self.dir / n for n in self.expected],
            vendored_docs=vendored if vendored is not None else self.vendored,
            companion_modules=companion if companion is not None else self.companion,
            libdir=self.libdir)

    def test_regression_same_header_changed_body(self):
        path = self.dir / FIRST_SPEC
        body = path.read_text(encoding="utf-8")
        changed = body.replace('"bindings": []', '"bindings": [{"unexpected":true}]')
        self.assertNotEqual(body, changed)
        path.write_text(changed, encoding="utf-8")
        self.assertEqual(self.gate(), ["producer-doc:stale " + FIRST_SPEC])

    def test_negative_missing_or_unreadable_manifest(self):
        manifest = self.closure_dir / closure.FRONTEND_DOCUMENTS_NAME
        manifest.unlink()
        self.assertEqual(self.gate(), ["producer-doc:invalid-manifest"])
        manifest.write_bytes(b"\xff")
        self.assertEqual(self.gate(), ["producer-doc:invalid-manifest"])

    def test_positive_full_set_fresh_stamp_passes(self):
        self.assertEqual(self.gate(), [])

    def test_positive_companion_provided_vendored_not_required(self):
        # No arithmetic: a reachable vendored module provided by the
        # companion drops out of the on-disk requirement by module.
        only_monad = [self.vendored[1]]
        self.assertEqual(
            self.gate(vendored=only_monad, companion={PANIC, MEM}), [])

    def test_regression_missing_doc_named_exactly(self):
        present = [self.dir / n for n in self.expected if n != FIRST_SPEC]
        self.assertEqual(self.gate(present=present),
                         [f"missing-doc:{FIRST_SPEC}"])

    def test_regression_absent_stamp_refuses(self):
        (self.closure_dir / closure.FRONTEND_STAMP_NAME).unlink()
        problems = self.gate()
        self.assertEqual(len(problems), 1)
        self.assertTrue(problems[0].startswith("producer-stamp:absent-or-unreadable"))

    def test_negative_stale_stamp_refuses(self):
        (self.closure_dir / closure.FRONTEND_STAMP_NAME).write_text(
            "0" * 64 + "\n", encoding="utf-8")
        problems = self.gate()
        self.assertEqual(len(problems), 1)
        self.assertTrue(problems[0].startswith("producer-stamp:stale"))

    def test_negative_unreadable_stamp_refuses(self):
        stamp = self.closure_dir / closure.FRONTEND_STAMP_NAME
        stamp.unlink()
        stamp.mkdir()
        problems = self.gate()
        self.assertEqual(len(problems), 1)
        self.assertTrue(problems[0].startswith("producer-stamp:absent-or-unreadable"))

    def test_negative_unavailable_fingerprint_refuses(self):
        problems = self.gate(exe=self.dir / "no-such-exe")
        self.assertEqual(len(problems), 1)
        self.assertTrue(problems[0].startswith("producer-stamp:unavailable"))

    def test_negative_missing_vendored_named_exactly(self):
        self.assertEqual(self.gate(vendored=[self.vendored[1]]),
                         [f"missing-vendored-doc:{MEM}.jstg.json"])

    def test_negative_companion_without_panic_refuses(self):
        problems = self.gate(companion=set())
        self.assertIn(f"missing-panic:{PANIC} not provided by the "
                      "production boot companion", problems)

    def test_negative_duplicate_module_refuses(self):
        # Genuine same-unit duplicate: a second copy of the exact
        # spec document (same filename, same registered unit
        # ghc-internal) under a different directory. The former
        # ghc-internal-9.1401_-prefixed spelling was not a
        # registered identity for this bare spec row.
        present = [self.dir / n for n in self.expected]
        present.append(shaped_doc(self.dir / "dup" / FIRST_SPEC))
        problems = self.gate(present=present)
        self.assertEqual(len(problems), 1)
        self.assertTrue(problems[0].startswith(
            "duplicate-module:GHC.Internal.Conc.Bound"))

    def test_positive_distinct_registered_units_share_module(self):
        # Approved named-unit policy: two separately verified
        # registered unit ids may share a module (filepath vs the
        # template-haskell vendored copy of System.FilePath).
        docs = [shaped_doc(self.dir / "a" /
                           "filepath-1.5.4.0_System.FilePath.jstg.json"),
                shaped_doc(self.dir / "b" /
                           "template-haskell-2.24.0.0_System.FilePath.jstg.json")]
        self.assertEqual(jar.doc_identity_problems(docs), [])

    def test_negative_same_unit_duplicate_refuses(self):
        docs = [shaped_doc(self.dir / "a" /
                           "filepath-1.5.4.0_System.FilePath.jstg.json"),
                shaped_doc(self.dir / "b" /
                           "filepath-1.5.4.0_System.FilePath.jstg.json")]
        problems = jar.doc_identity_problems(docs)
        self.assertEqual(len(problems), 1)
        self.assertTrue(problems[0].startswith(
            "duplicate-module:System.FilePath"))


if __name__ == "__main__":
    unittest.main()
