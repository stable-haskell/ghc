# SPDX-License-Identifier: Apache-2.0
"""Focused regression: testsuite-closure interface-hash consistency.

`UpstreamTestsuiteBatchDriver` admits the combined boot + testsuite-closure
program only when every `interface.imports` entry referencing a module in the
program carries that module's `interface.hash` (`Main.agree`). Closure
documents are compiled from source at `-O1` against the installed `-O1`
`.hi` interfaces, so they agree as emitted: `check_closure_agrees`
reports mismatches read-only, and stale documents are rebuilt, never
hash-edited. These legs pin the read-only check on synthetic documents
plus the `-O1` build flags; no frontend, Nix store, or `.build` tree runs
here.
"""
from __future__ import annotations

import json
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))

from build_testsuite_closure import (  # noqa: E402
    _doc_module_name,
    _oot_include_dirs,
    _oot_module_dir,
    check_closure_agrees,
)


def _doc(name: str, unit: str, digest: str, imports: list) -> dict:
    return {
        "module": {"name": name, "unit": unit},
        "interface": {"hash": digest, "imports": imports},
        "bindings": [],
    }


class CheckClosureAgrees(unittest.TestCase):
    def setUp(self):
        import tempfile

        self.tmp = tempfile.TemporaryDirectory(prefix="closure-hashes-")
        self.addCleanup(self.tmp.cleanup)
        self.build = Path(self.tmp.name)
        self.boot = self.build / "boot-archive" / "docs"
        self.closure = self.build / "testsuite-closure"
        self.boot.mkdir(parents=True)
        self.closure.mkdir(parents=True)

    def write(self, directory: Path, filename: str, doc: dict) -> Path:
        path = directory / filename
        path.write_text(
            json.dumps(doc, separators=(",", ":"), ensure_ascii=False),
            encoding="utf-8",
        )
        return path

    def test_agreeing_program_reports_no_mismatches(self):
        self.write(
            self.boot,
            "GHC.Internal.Base.jstg.json",
            _doc("GHC.Internal.Base", "ghc-internal", "new-base-hash", []),
        )
        self.write(
            self.closure,
            "GHC.Internal.StaticPtr.jstg.json",
            _doc(
                "GHC.Internal.StaticPtr",
                "ghc-internal",
                "staticptr-hash",
                [{"module": "GHC.Internal.Base", "hash": "new-base-hash"}],
            ),
        )
        self.assertEqual(check_closure_agrees(self.build), [])

    def test_stale_hash_is_reported_not_rewritten(self):
        self.write(
            self.boot,
            "GHC.Internal.Base.jstg.json",
            _doc("GHC.Internal.Base", "ghc-internal", "new-base-hash", []),
        )
        stale = self.write(
            self.closure,
            "GHC.Internal.StaticPtr.jstg.json",
            _doc(
                "GHC.Internal.StaticPtr",
                "ghc-internal",
                "staticptr-hash",
                [{"module": "GHC.Internal.Base", "hash": "old-hi-hash"}],
            ),
        )
        before = stale.read_bytes()
        mismatches = check_closure_agrees(self.build)
        self.assertEqual(len(mismatches), 1)
        self.assertIn("GHC.Internal.StaticPtr", mismatches[0])
        self.assertIn("GHC.Internal.Base", mismatches[0])
        # Read-only: the stale document is byte-identical afterwards.
        self.assertEqual(stale.read_bytes(), before)

    def test_cross_unit_imports_are_ignored(self):
        self.write(
            self.boot,
            "Control.Applicative.jstg.json",
            _doc("Control.Applicative", "base-4.22.0.0", "boot-hash", []),
        )
        self.write(
            self.closure,
            "Data.Functor.Classes.jstg.json",
            _doc(
                "Data.Functor.Classes",
                "other-unit",
                "classes-hash",
                [{"module": "Control.Applicative", "hash": "whatever"}],
            ),
        )
        self.assertEqual(check_closure_agrees(self.build), [])

    def test_unknown_modules_are_ignored(self):
        self.write(
            self.closure,
            "Data.Functor.Classes.jstg.json",
            _doc(
                "Data.Functor.Classes",
                "base-4.22.0.0",
                "classes-hash",
                [{"module": "Not.In.Program", "hash": "whatever"}],
            ),
        )
        self.assertEqual(check_closure_agrees(self.build), [])

    def test_doc_module_name_shapes(self):
        self.assertEqual(
            _doc_module_name({"module": {"name": "M", "unit": "u"}}), "M"
        )
        self.assertEqual(_doc_module_name({"module": "M"}), "M")
        self.assertIsNone(_doc_module_name({"module": {"unit": "u"}}))
        self.assertIsNone(_doc_module_name({}))

    def test_ghc_internal_batch_build_uses_o1(self):
        text = (ROOT / "scripts/build_testsuite_closure.py").read_text(
            encoding="utf-8"
        )
        start = text.index('"--ghc-libdir", recipe["ghc_libdir"]')
        argv = text[start : text.index("*targets,", start)]
        self.assertIn('"-O1"', argv)
        self.assertNotIn('"-O0"', argv)

    def test_plain_build_uses_o1(self):
        # Every non-batch closure document must also match the -O1 boot
        # profile, or test programs referencing -O1 specializations fail
        # admission with "program binding not found" (e.g. T24245 needing
        # GHC.TypeNats.Experimental.$s^_$spowImpl).
        text = (ROOT / "scripts/build_testsuite_closure.py").read_text(
            encoding="utf-8"
        )
        start = text.index("def _build_plain(")
        argv = text[start : text.index("internal = [s for s in work")]
        self.assertIn('"-O1"', argv)
        self.assertNotIn('"-O0"', argv)

    def test_oot_batch_build_uses_o1(self):
        # Out-of-tree units (array/deepseq) compile whole-unit batches so
        # same-unit interface hashes are self-consistent by construction;
        # the batch must also match the -O1 boot profile.
        text = (ROOT / "scripts/build_testsuite_closure.py").read_text(
            encoding="utf-8"
        )
        start = text.index("def _build_oot_batch(")
        argv = text[start : text.index("internal = [s for s in work")]
        self.assertIn('"-O1"', argv)
        self.assertNotIn('"-O0"', argv)

    def test_oot_src_subdir_resolution(self):
        # containers/binary/text nest their module tree under src/ while
        # include/ stays at the package root; top-level units resolve in
        # place. This pins the layout contract without invoking the
        # frontend, Nix store, or `.build` tree.
        import tempfile

        with tempfile.TemporaryDirectory(prefix="oot-layout-") as tmp:
            root = Path(tmp)
            (root / "src" / "Data").mkdir(parents=True)
            (root / "src" / "Data" / "Map.hs").write_text(
                "module Data.Map where\n", encoding="utf-8"
            )
            (root / "include").mkdir()
            (root / "Data").mkdir()
            (root / "Data" / "Set.hs").write_text(
                "module Data.Set where\n", encoding="utf-8"
            )
            self.assertEqual(
                _oot_module_dir(root, "containers-0.8", "Data.Map"), root / "src"
            )
            self.assertEqual(
                _oot_module_dir(root, "containers-0.8", "Data.Set"), root
            )
            self.assertEqual(
                _oot_include_dirs(root, "containers-0.8", "Data.Map"),
                [str(root / "include")],
            )

    def test_no_post_compile_hash_editing(self):
        # The compiler's "compiled against another version" refusal is
        # deliberate: the builder must never rewrite recorded hashes.
        text = (ROOT / "scripts/build_testsuite_closure.py").read_text(
            encoding="utf-8"
        )
        self.assertNotIn("normalize_closure_import_hashes", text)
        self.assertNotIn('imp["hash"] =', text)
        self.assertNotIn("realigned", text)

    def test_ensure_closure_unlinks_boot_archive_duplicates(self):
        import tempfile
        from build_testsuite_closure import CLOSURE_SPECS, ensure_testsuite_closure

        with tempfile.TemporaryDirectory(prefix="closure-dedup-") as tmp:
            b = Path(tmp)
            boot_docs = b / "boot-archive" / "docs"
            closure = b / "testsuite-closure"
            boot_docs.mkdir(parents=True)
            closure.mkdir(parents=True)
            for name, *_ in CLOSURE_SPECS:
                (closure / name).write_text("{}", encoding="utf-8")
            dup = CLOSURE_SPECS[0][0]
            (boot_docs / dup).write_text("{}", encoding="utf-8")
            ensure_testsuite_closure(b)
            self.assertFalse((closure / dup).exists())

    def test_ensure_closure_unlinks_versioned_module_duplicate(self):
        # Regression: a closure document carried under a versioned file
        # name (base-4.22.0.0_Data.Char.jstg.json) duplicates the boot
        # document (Data.Char.jstg.json) by module. The batch driver keys
        # the frozen boot program by module and fatals on duplicates, so
        # the versioned copy must be unlinked and never rebuilt.
        import tempfile
        from build_testsuite_closure import ensure_testsuite_closure

        with tempfile.TemporaryDirectory(prefix="closure-moddedup-") as tmp:
            b = Path(tmp)
            boot_docs = b / "boot-archive" / "docs"
            closure = b / "testsuite-closure"
            boot_docs.mkdir(parents=True)
            closure.mkdir(parents=True)
            (boot_docs / "Data.Char.jstg.json").write_text(
                json.dumps(_doc("Data.Char", "base-4.22.0.0", "h", [])),
                encoding="utf-8",
            )
            dup = closure / "base-4.22.0.0_Data.Char.jstg.json"
            dup.write_text(
                json.dumps(_doc("Data.Char", "base-4.22.0.0", "h", [])),
                encoding="utf-8",
            )
            ensure_testsuite_closure(b)
            self.assertFalse(dup.exists())

    def test_ensure_closure_retains_distinct_modules(self):
        # Positive: closure documents whose module is absent from the
        # boot docs are retained, even while a neighboring module
        # duplicates (Data.Char in boot, Data.List only in closure).
        import tempfile
        from build_testsuite_closure import ensure_testsuite_closure

        with tempfile.TemporaryDirectory(prefix="closure-retain-") as tmp:
            b = Path(tmp)
            boot_docs = b / "boot-archive" / "docs"
            closure = b / "testsuite-closure"
            boot_docs.mkdir(parents=True)
            closure.mkdir(parents=True)
            (boot_docs / "Data.Char.jstg.json").write_text(
                json.dumps(_doc("Data.Char", "base-4.22.0.0", "h", [])),
                encoding="utf-8",
            )
            keep = closure / "base-4.22.0.0_Data.List.jstg.json"
            keep.write_text(
                json.dumps(_doc("Data.List", "base-4.22.0.0", "h", [])),
                encoding="utf-8",
            )
            dropped = closure / "base-4.22.0.0_Data.Char.jstg.json"
            dropped.write_text(
                json.dumps(_doc("Data.Char", "base-4.22.0.0", "h", [])),
                encoding="utf-8",
            )
            ensure_testsuite_closure(b)
            self.assertTrue(keep.is_file())
            self.assertFalse(dropped.exists())

    def test_ensure_closure_malformed_boot_json_failsafe(self):
        # Negative: malformed boot JSON is skipped, never fatal, and
        # never unlinks an unrelated closure document.
        import tempfile
        from build_testsuite_closure import ensure_testsuite_closure

        with tempfile.TemporaryDirectory(prefix="closure-badjson-") as tmp:
            b = Path(tmp)
            boot_docs = b / "boot-archive" / "docs"
            closure = b / "testsuite-closure"
            boot_docs.mkdir(parents=True)
            closure.mkdir(parents=True)
            (boot_docs / "Data.Char.jstg.json").write_text(
                "{not valid json", encoding="utf-8"
            )
            keep = closure / "base-4.22.0.0_Data.Char.jstg.json"
            keep.write_text(
                json.dumps(_doc("Data.Char", "base-4.22.0.0", "h", [])),
                encoding="utf-8",
            )
            ensure_testsuite_closure(b)
            self.assertTrue(keep.is_file())


if __name__ == "__main__":
    unittest.main()
