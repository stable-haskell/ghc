#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""cedges71 triad: jarstamp70 production-companion gate, real-shaped docs.

Regression: the gate trusted filenames alone, so a wrong-unit renamed
substitute, a truncated document, or a spurious extra document passed
the stamped companion lane (and a digest hit could reuse it). The gate
now requires exact expected filenames with real JSTG content declaring
the filename module/unit, and refuses extras beyond the expected set,
the vendored pair the companion lacks, and the pinned TH subset.
"""
import json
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

PANIC = "GHC.Internal.Prim.Panic"
MEM = "GHC.Internal.System.Mem"
MONAD = "GHC.Internal.Control.Monad"
PROCESS_DOC = "process-1.6.29.0_System.Process.jstg.json"
BOUND_DOC = "GHC.Internal.Conc.Bound.jstg.json"


_SPEC_BY_FILE = {spec[0]: spec for spec in closure.CLOSURE_SPECS}


def split_name(name):
    # Registered rows win by exact filename: widened bare rows are
    # not all ghc-internal (e.g. Control.Arrow is base-4.22.0.0,
    # Control.DeepSeq is deepseq-1.5.1.0). The ghc-internal fallback
    # below is only for non-spec bare names (the Panic owner unit
    # and literal controls such as Acme.Widget), where it is a
    # known spec unit and the gate's extra-doc refusal decides.
    spec = _SPEC_BY_FILE.get(name)
    if spec is not None:
        return spec[1], spec[3]
    stem = name[: -len(".jstg.json")]
    head, sep, tail = stem.partition("_")
    if sep and tail[:1].isupper():
        return head, tail
    return "ghc-internal", stem


def shaped_doc(path, module=None, unit=None, raw=None):
    path.parent.mkdir(parents=True, exist_ok=True)
    if raw is not None:
        path.write_text(raw, encoding="utf-8")
        return path
    file_unit, file_module = split_name(path.name)
    doc = {"module": {"name": module or file_module,
                      "unit": unit or file_unit},
           "bindings": [], "version": "2.3-draft"}
    path.write_text(json.dumps(doc), encoding="utf-8")
    return path


class Cedges71Triad(unittest.TestCase):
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
        self.assertIn(PROCESS_DOC, self.expected)
        self.assertIn(BOUND_DOC, self.expected)
        self.present = [shaped_doc(self.dir / n) for n in self.expected]
        self.vendored = [shaped_doc(self.dir / f"{m}.jstg.json")
                         for m in (MEM, MONAD, PANIC)]
        (self.closure_dir / closure.FRONTEND_DOCUMENTS_NAME).write_text(
            closure._documents_manifest_text(self.dir, set(self.expected)), encoding="utf-8")
        self.companion = {PANIC}

    def gate(self, present=None, vendored=None, companion=None):
        return jar.production_companion_refusals(
            closure_dir=self.closure_dir, exe_path=self.exe, boot_docs=[],
            present_docs=present if present is not None else self.present,
            vendored_docs=vendored if vendored is not None else self.vendored,
            companion_modules=companion if companion is not None else self.companion,
            libdir=self.libdir)

    def doc(self, name):
        return shaped_doc(self.dir / name)

    def test_regression_every_spec_filename_declares_registered_unit(self):
        # Red before the fix: bare widened rows fell back to
        # ghc-internal and the gate reported doc-unit-mismatch for
        # Control.Arrow etc. (57 mismatches in verify305).
        for out_name, unit, _src, module in closure.CLOSURE_SPECS:
            self.assertEqual(split_name(out_name), (unit, module),
                             out_name)
        # Independent literals, not derived from the spec table.
        self.assertEqual(split_name("Control.Arrow.jstg.json"),
                         ("base-4.22.0.0", "Control.Arrow"))
        self.assertEqual(split_name("Control.DeepSeq.jstg.json"),
                         ("deepseq-1.5.1.0", "Control.DeepSeq"))
        self.assertEqual(split_name("Text.Printf.jstg.json"),
                         ("base-4.22.0.0", "Text.Printf"))
        self.assertEqual(split_name("GHC.Internal.Conc.Bound.jstg.json"),
                         ("ghc-internal", "GHC.Internal.Conc.Bound"))
        # Non-spec bare fallback preserved (Panic owner unit).
        self.assertEqual(split_name(f"{PANIC}.jstg.json"),
                         ("ghc-internal", PANIC))

    def test_negative_bare_spec_declaring_ghc_internal_refuses(self):
        bad = shaped_doc(self.dir / "Control.Arrow.jstg.json",
                         unit="ghc-internal")
        present = [bad if p.name == "Control.Arrow.jstg.json" else p
                   for p in self.present]
        self.assertEqual(self.gate(present=present),
                         ["doc-unit-mismatch:Control.Arrow.jstg.json"])

    def test_positive_exact_set_with_th_subset_passes(self):
        th_doc = self.doc("ghc-boot-th-9.14_GHC.Boot.TH.PprLib.jstg.json")
        present = [*self.present, th_doc]
        self.assertEqual(self.gate(present=present), [])

    def test_positive_companion_provided_vendored_not_required(self):
        self.assertEqual(
            self.gate(vendored=[self.vendored[1]], companion={PANIC, MEM}),
            [])

    def test_regression_wrong_unit_renamed_substitute_refuses(self):
        substitute = self.doc("bytestring-0.12.2.0_System.Process.jstg.json")
        present = [substitute if p.name == PROCESS_DOC else p
                   for p in self.present]
        self.assertEqual(self.gate(present=present),
                         [f"missing-doc:{PROCESS_DOC}"])

    def test_negative_wrong_unit_content_refuses(self):
        bad = shaped_doc(self.dir / PROCESS_DOC, unit="unix-2.8.8.0")
        present = [bad if p.name == PROCESS_DOC else p for p in self.present]
        self.assertEqual(self.gate(present=present),
                         [f"doc-unit-mismatch:{PROCESS_DOC}"])

    def test_negative_module_content_mismatch_refuses(self):
        bad = shaped_doc(self.dir / BOUND_DOC, module="GHC.Internal.Control.Arrow")
        present = [bad if p.name == BOUND_DOC else p for p in self.present]
        self.assertEqual(self.gate(present=present),
                         [f"doc-module-mismatch:{BOUND_DOC}"])

    def test_negative_truncated_doc_refuses(self):
        bad = shaped_doc(self.dir / PROCESS_DOC,
                         raw='{"module": {"name": "System.Process", "un')
        present = [bad if p.name == PROCESS_DOC else p for p in self.present]
        self.assertEqual(self.gate(present=present),
                         [f"truncated-doc:{PROCESS_DOC}"])

    def test_negative_absent_doc_file_refuses(self):
        absent = self.dir / PROCESS_DOC
        absent.unlink()
        present = [absent if p.name == PROCESS_DOC else p
                   for p in self.present]
        self.assertEqual(self.gate(present=present),
                         [f"unreadable-doc:{PROCESS_DOC}"])

    def test_negative_spurious_extra_docs_refuse(self):
        panic = self.doc(f"{PANIC}.jstg.json")
        acme = self.doc("Acme.Widget.jstg.json")
        self.assertEqual(self.gate(present=[*self.present, panic]),
                         [f"extra-doc:{PANIC}.jstg.json"])
        self.assertEqual(self.gate(present=[*self.present, acme]),
                         [f"extra-doc:Acme.Widget.jstg.json"])

    def test_negative_missing_exact_doc_named(self):
        present = [p for p in self.present if p.name != BOUND_DOC]
        self.assertEqual(self.gate(present=present),
                         [f"missing-doc:{BOUND_DOC}"])


if __name__ == "__main__":
    unittest.main()
