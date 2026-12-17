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
import os
import sys
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))

from build_testsuite_closure import (  # noqa: E402
    NATIVE_9141_O2_UNITS,
    OOT_OPT_FLAGS,
    PINNED_SOURCE,
    _doc_module_name,
    _oot_include_dirs,
    _oot_module_dir,
    _oot_opt_flags,
    _find_hsc2hs,
    _invoke_hsc2hs,
    _prepare_hsc_relative_source,
    _preprocess_hsc_modules,
    _sha256_file,
    check_closure_agrees,
    unified_producer_fingerprint,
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

    def _ensure_refuses_without_producer(self, build: Path) -> str:
        # Fixture wiring (regression): dedup cleanup runs before the
        # producer preflight, but the ambient stage1 exe (9.14.1 with
        # no matching libdir on this host) used to abort
        # `ensure_testsuite_closure` before that checkpoint, making
        # the outcome host-dependent. Pin the environment instead:
        # `GHC_JVM_EXE` names a path that does not exist (never a
        # fake producer executable), profile/boot/driver overrides
        # are cleared, so the legacy pinned profile resolves and the
        # rebuild preflight fails closed deterministically. The
        # caller then asserts the cleanup that already happened.
        from build_testsuite_closure import ensure_testsuite_closure

        missing_exe = build / "missing-stage1-exe-ghc"
        self.assertFalse(missing_exe.exists())
        with mock.patch.dict(
            os.environ, {"GHC_JVM_EXE": str(missing_exe)}
        ):
            for var in (
                "GHC_JVM_CAPTURE_LIBDIR",
                "GHC_JVM_BOOT_DOCS_DIR",
                "GHC_JVM_BACKEND_DRIVER",
                "GHC_JVM_USE_EXE_GHC",
            ):
                os.environ.pop(var, None)
            with self.assertRaises(ValueError) as cm:
                ensure_testsuite_closure(build)
        message = str(cm.exception)
        self.assertIn("unified document producer unavailable", message)
        self.assertIn("stage1 exe:ghc unified producer", message)
        return message

    def _script_segment(self, start_marker: str) -> str:
        text = (ROOT / "scripts/build_testsuite_closure.py").read_text(
            encoding="utf-8"
        )
        start = text.index(start_marker)
        nxt = text.find("\n        def ", start + len(start_marker))
        return text[start:] if nxt == -1 else text[start:nxt]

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
        # Real flow (regression): the argv no longer spells a literal
        # "-O1"; it spreads `_oot_opt_flags("ghc-internal",
        # is_9141=_is_9141)`. Default profile (is_9141=False) yields
        # exactly ["-O1"]; the separately supported 9.14.1 profile
        # yields ["-O2"] for this native unit. Both expansions are
        # exercised through the real function, not the source text.
        text = (ROOT / "scripts/build_testsuite_closure.py").read_text(
            encoding="utf-8"
        )
        marker = '*_oot_opt_flags("ghc-internal", is_9141=_is_9141)'
        start = text.index(marker)
        argv = text[max(0, start - 800) : text.index("*targets,", start)]
        self.assertIn(marker, argv)
        self.assertIn('"--jstg-out"', argv)
        self.assertNotIn('"-O0"', argv)
        self.assertIn("ghc-internal", NATIVE_9141_O2_UNITS)
        self.assertEqual(_oot_opt_flags("ghc-internal"), ["-O1"])
        self.assertEqual(
            _oot_opt_flags("ghc-internal", is_9141=True), ["-O2"]
        )
        # The expanded default flags are what the spread puts in argv.
        self.assertEqual(
            [*_oot_opt_flags("ghc-internal", is_9141=False)], ["-O1"]
        )

    def test_plain_build_uses_o1(self):
        # Every non-batch closure document must also match the -O1 boot
        # profile, or test programs referencing -O1 specializations fail
        # admission with "program binding not found" (e.g. T24245 needing
        # GHC.TypeNats.Experimental.$s^_$spowImpl). Real flow: the argv
        # spreads `_oot_opt_flags(unit_id, is_9141=_is_9141)`; under the
        # default profile a generic unit (and base) expands to ["-O1"],
        # while the 9.14.1 alternate profile keeps base at ["-O2"].
        segment = self._script_segment("def _build_plain(")
        self.assertIn(
            "*_oot_opt_flags(unit_id, is_9141=_is_9141)", segment
        )
        self.assertNotIn('"-O0"', segment)
        self.assertNotIn("unix-2.8.8.0", OOT_OPT_FLAGS)
        self.assertEqual(_oot_opt_flags("unix-2.8.8.0"), ["-O1"])
        self.assertEqual(_oot_opt_flags("base-4.22.0.0"), ["-O1"])
        self.assertEqual(
            _oot_opt_flags("base-4.22.0.0", is_9141=True), ["-O2"]
        )
        self.assertEqual(
            [*_oot_opt_flags("unix-2.8.8.0", is_9141=False)], ["-O1"]
        )

    def test_oot_batch_build_uses_o1(self):
        # Out-of-tree units (array/deepseq) compile whole-unit batches so
        # same-unit interface hashes are self-consistent by construction;
        # the batch must also match the -O1 boot profile for units with
        # no package-specific override. Real flow: the argv spreads
        # `_oot_opt_flags(unit_id, is_9141=_is_9141)`; default-profile
        # expansion for a generic OOT unit is ["-O1"], and packages with
        # their own -O2 library profile (containers/bytestring) keep
        # exactly `OOT_OPT_FLAGS` in both profiles (separately supported
        # alternate, not weakened to -O1).
        segment = self._script_segment("def _build_oot_batch(")
        self.assertIn(
            "*_oot_opt_flags(unit_id, is_9141=_is_9141)", segment
        )
        self.assertNotIn('"-O0"', segment)
        self.assertNotIn("unix-2.8.8.0", OOT_OPT_FLAGS)
        self.assertEqual(_oot_opt_flags("unix-2.8.8.0"), ["-O1"])
        self.assertEqual(
            _oot_opt_flags("unix-2.8.8.0", is_9141=True), ["-O1"]
        )
        for unit, flags in OOT_OPT_FLAGS.items():
            self.assertEqual(flags[0], "-O2")
            self.assertEqual(_oot_opt_flags(unit), flags)
            self.assertEqual(_oot_opt_flags(unit, is_9141=True), flags)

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
        # Regression + positive + negative: with no unified producer
        # available the call fails closed (never fakes one), but the
        # same-filename boot duplicate is already unlinked and a
        # non-duplicate closure document is retained untouched.
        import tempfile
        from build_testsuite_closure import CLOSURE_SPECS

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
            self._ensure_refuses_without_producer(b)
            self.assertFalse((closure / dup).exists())
            self.assertTrue((closure / CLOSURE_SPECS[1][0]).is_file())
            self.assertTrue((boot_docs / dup).is_file())

    def test_ensure_closure_unlinks_versioned_module_duplicate(self):
        # Regression: a closure document carried under a versioned file
        # name (base-4.22.0.0_Data.Char.jstg.json) duplicates the boot
        # document (Data.Char.jstg.json) by module. The batch driver keys
        # the frozen boot program by module and fatals on duplicates, so
        # the versioned copy must be unlinked and never rebuilt.
        import tempfile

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
            self._ensure_refuses_without_producer(b)
            self.assertFalse(dup.exists())
            self.assertTrue((boot_docs / "Data.Char.jstg.json").is_file())

    def test_ensure_closure_retains_distinct_modules(self):
        # Positive: closure documents whose module is absent from the
        # boot docs are retained, even while a neighboring module
        # duplicates (Data.Char in boot, Data.List only in closure).
        import tempfile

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
            self._ensure_refuses_without_producer(b)
            self.assertTrue(keep.is_file())
            self.assertFalse(dropped.exists())

    def test_ensure_closure_malformed_boot_json_failsafe(self):
        # Negative: malformed boot JSON is skipped, never fatal (the
        # only refusal is the pinned missing-producer preflight), and
        # never unlinks an unrelated closure document. Fixture wiring:
        # the malformed boot doc names Data.Char by file stem (real
        # stem-fallback behaviour), so the retained closure document
        # is the unrelated Data.List -- a same-module Data.Char
        # closure copy would be a genuine module duplicate.
        import tempfile

        with tempfile.TemporaryDirectory(prefix="closure-badjson-") as tmp:
            b = Path(tmp)
            boot_docs = b / "boot-archive" / "docs"
            closure = b / "testsuite-closure"
            boot_docs.mkdir(parents=True)
            closure.mkdir(parents=True)
            bad_boot = boot_docs / "Data.Char.jstg.json"
            bad_boot.write_text("{not valid json", encoding="utf-8")
            keep = closure / "base-4.22.0.0_Data.List.jstg.json"
            keep.write_text(
                json.dumps(_doc("Data.List", "base-4.22.0.0", "h", [])),
                encoding="utf-8",
            )
            same_name = closure / "base-4.22.0.0_Data.Char.jstg.json"
            same_name.write_text(
                json.dumps(_doc("Data.Char", "base-4.22.0.0", "h", [])),
                encoding="utf-8",
            )
            before = keep.read_bytes()
            message = self._ensure_refuses_without_producer(b)
            self.assertNotIn("not valid json", message)
            self.assertEqual(keep.read_bytes(), before)
            self.assertFalse(same_name.exists())
            self.assertEqual(
                bad_boot.read_text(encoding="utf-8"), "{not valid json"
            )


class HscRelativeSourceInvocation(unittest.TestCase):
    """hsc2hs must see the normative relative `libraries/...` spelling.

    Regression: invoking hsc2hs with the physical tarball-cache path
    baked a host-specific absolute `.build/testsuite-closure-sources/
    unix-2.8.8.0/...hsc` location into the generated `.hs` (surfacing
    as the `mkdirExists` `HasCallStack` path), instead of the
    normative `libraries/unix/System/Posix/PosixPath/FilePath.hsc`.
    """

    UNIT = "unix-2.8.8.0"
    MOD = "System.Posix.PosixPath.FilePath"
    REL = Path("libraries/unix/System/Posix/PosixPath/FilePath.hsc")

    def _tarball_pkg(self, checkout: Path) -> tuple[Path, Path]:
        pkg = (checkout / ".build/testsuite-closure-sources"
               / "unix-2.8.8.0/unix-2.8.8.0")
        src = pkg / "System/Posix/PosixPath/FilePath.hsc"
        src.parent.mkdir(parents=True)
        src.write_text("-- fake .hsc bytes for FilePath\n", encoding="utf-8")
        return pkg, src

    def test_regression_relative_spelling_from_any_checkout(self):
        import tempfile

        spellings = []
        with tempfile.TemporaryDirectory(prefix="hsc-rel-") as tmp:
            for name in ("host-a", "host-b/deeper"):
                pkg, src = self._tarball_pkg(Path(tmp) / name)
                cwd_root = Path(tmp) / (name + "-cwd")
                cwd, rel = _prepare_hsc_relative_source(
                    src, pkg, self.UNIT, self.MOD, cwd_root)
                self.assertEqual(cwd, cwd_root)
                self.assertEqual(rel, self.REL)
                self.assertFalse(rel.is_absolute())
                spellings.append(rel.as_posix())
                staged = cwd_root / self.REL
                self.assertTrue(staged.is_file())
                self.assertFalse(staged.is_symlink())
                self.assertEqual(staged.read_bytes(), src.read_bytes())
                self.assertEqual(_sha256_file(staged), _sha256_file(src))
        # Identical normative spelling from different checkout locations.
        self.assertEqual(len(set(spellings)), 1)

    def test_positive_real_pinned_hsc_when_available(self):
        import tempfile

        real = (PINNED_SOURCE / "libraries/base/src/System/CPUTime.hsc")
        if not real.is_file():
            self.skipTest("pinned in-tree .hsc source not available")
        with tempfile.TemporaryDirectory(prefix="hsc-real-") as tmp:
            cwd_root = Path(tmp) / "cwd"
            _cwd, rel = _prepare_hsc_relative_source(
                real, PINNED_SOURCE / "libraries/base/src",
                "base-4.22.0.0", "System.CPUTime", cwd_root)
            self.assertEqual(
                rel, Path("libraries/base/src/System/CPUTime.hsc"))
            self.assertEqual(_sha256_file(cwd_root / rel),
                             _sha256_file(real))

    def test_restage_idempotent_but_changed_source_digest_refused(self):
        # Digest invalidation: identical bytes re-stage cleanly, but a
        # changed physical source must refuse against the staged copy
        # rather than silently reuse it.
        import tempfile

        with tempfile.TemporaryDirectory(prefix="hsc-digest-") as tmp:
            pkg, src = self._tarball_pkg(Path(tmp) / "co")
            cwd_root = Path(tmp) / "cwd"
            _prepare_hsc_relative_source(src, pkg, self.UNIT, self.MOD,
                                         cwd_root)
            _prepare_hsc_relative_source(src, pkg, self.UNIT, self.MOD,
                                         cwd_root)
            before = (cwd_root / self.REL).read_bytes()
            src.write_text("-- changed .hsc bytes\n", encoding="utf-8")
            with self.assertRaises(ValueError):
                _prepare_hsc_relative_source(src, pkg, self.UNIT, self.MOD,
                                             cwd_root)
            self.assertEqual((cwd_root / self.REL).read_bytes(), before)

    def test_negative_unknown_spec_refused(self):
        import tempfile

        with tempfile.TemporaryDirectory(prefix="hsc-neg-") as tmp:
            pkg, src = self._tarball_pkg(Path(tmp) / "co")
            cwd_root = Path(tmp) / "cwd"
            with self.assertRaises(ValueError):
                _prepare_hsc_relative_source(src, pkg, self.UNIT,
                                             "No.Such.Module", cwd_root)
            self.assertFalse((cwd_root / self.REL).exists())

    def test_negative_source_outside_pkg_root_refused(self):
        import tempfile

        with tempfile.TemporaryDirectory(prefix="hsc-neg-") as tmp:
            pkg, _src = self._tarball_pkg(Path(tmp) / "co")
            outsider = Path(tmp) / "elsewhere/FilePath.hsc"
            outsider.parent.mkdir(parents=True)
            outsider.write_text("-- outsider\n", encoding="utf-8")
            with self.assertRaises(ValueError):
                _prepare_hsc_relative_source(outsider, pkg, self.UNIT,
                                             self.MOD, Path(tmp) / "cwd")

    def test_negative_symlink_staged_source_refused(self):
        import tempfile

        with tempfile.TemporaryDirectory(prefix="hsc-neg-") as tmp:
            pkg, src = self._tarball_pkg(Path(tmp) / "co")
            cwd_root = Path(tmp) / "cwd"
            staged = cwd_root / self.REL
            staged.parent.mkdir(parents=True)
            staged.symlink_to(src)
            with self.assertRaises(ValueError):
                _prepare_hsc_relative_source(src, pkg, self.UNIT, self.MOD,
                                             cwd_root)

    def test_hsc_call_site_uses_isolated_cwd_relative_spelling(self):
        text = (ROOT / "scripts/build_testsuite_closure.py").read_text(
            encoding="utf-8"
        )
        start = text.index("def _preprocess_hsc_modules(")
        segment = text[start:text.index(
            "\ndef _prepare_hsc_relative_source(", start)]
        self.assertIn("_prepare_hsc_relative_source(", segment)
        self.assertIn('hargv += [str(hsc_rel), "-o", str(gen)]', segment)
        self.assertIn("cwd=str(hsc_cwd)", segment)
        self.assertNotIn('hargv += [str(src), "-o", str(gen)]', segment)
        batch_start = text.index("def _build_oot_batch(")
        batch_segment = text[batch_start:text.index(
            "def _build_in_tree_batch(", batch_start)]
        self.assertIn("_preprocess_hsc_modules(", batch_segment)
        self.assertNotIn('hargv += [str(src), "-o", str(gen)]',
                         batch_segment)

    def test_positive_time_lib_and_process_9141_and_base_layouts(self):
        import tempfile

        cases = [
            ("time-root", "lib/Data/Time/Clock/Internal/CTimespec.hsc",
             "time-1.15", "Data.Time.Clock.Internal.CTimespec",
             "libraries/time/lib/Data/Time/Clock/Internal/CTimespec.hsc"),
            ("base-root/src", "System/CPUTime.hsc",
             "base-4.22.0.0", "System.CPUTime",
             "libraries/base/src/System/CPUTime.hsc"),
            ("raw/libraries/process",
             "System/Process/CommunicationHandle/Internal.hsc",
             "process-1.6.29.0",
             "System.Process.CommunicationHandle.Internal",
             "libraries/process/System/Process/"
             "CommunicationHandle/Internal.hsc"),
        ]
        with tempfile.TemporaryDirectory(prefix="hsc-layouts-") as tmp:
            for i, (root_rel, src_rel, unit, mod, expected) in \
                    enumerate(cases):
                pkg = Path(tmp) / root_rel
                src = pkg / src_rel
                src.parent.mkdir(parents=True)
                src.write_text("-- fake .hsc bytes\n", encoding="utf-8")
                cwd_root = Path(tmp) / ("cwd%d" % i)
                _cwd, rel = _prepare_hsc_relative_source(
                    src, pkg, unit, mod, cwd_root)
                self.assertEqual(rel, Path(expected))
                self.assertEqual((cwd_root / rel).read_bytes(),
                                 src.read_bytes())

    def test_positive_intermediate_dir_symlink_resolves_under_pkg(self):
        import tempfile

        with tempfile.TemporaryDirectory(prefix="hsc-link-") as tmp:
            pkg, _src = self._tarball_pkg(Path(tmp) / "co")
            alias = Path(tmp) / "alias-root"
            alias.symlink_to(pkg, target_is_directory=True)
            _cwd, rel = _prepare_hsc_relative_source(
                alias / "System/Posix/PosixPath/FilePath.hsc", alias,
                self.UNIT, self.MOD, Path(tmp) / "cwd-alias")
            self.assertEqual(rel, self.REL)
            inner = pkg / "linked"
            inner.symlink_to(pkg / "System/Posix/PosixPath",
                             target_is_directory=True)
            _cwd, rel = _prepare_hsc_relative_source(
                inner / "FilePath.hsc", pkg, self.UNIT, self.MOD,
                Path(tmp) / "cwd-inner")
            self.assertEqual(rel, self.REL)

    def test_negative_final_symlink_and_escaping_symlink_refused(self):
        import tempfile

        with tempfile.TemporaryDirectory(prefix="hsc-linkneg-") as tmp:
            pkg, src = self._tarball_pkg(Path(tmp) / "co")
            link = src.parent / "Alias.hsc"
            link.symlink_to(src)
            with self.assertRaises(ValueError):
                _prepare_hsc_relative_source(
                    link, pkg, self.UNIT, self.MOD, Path(tmp) / "cwd1")
            outside = Path(tmp) / "outside/System/Posix/PosixPath"
            outside.mkdir(parents=True)
            (outside / "FilePath.hsc").write_text(
                "-- outside\n", encoding="utf-8")
            escape = pkg / "escape"
            escape.symlink_to(Path(tmp) / "outside",
                              target_is_directory=True)
            with self.assertRaises(ValueError):
                _prepare_hsc_relative_source(
                    escape / "System/Posix/PosixPath/FilePath.hsc", pkg,
                    self.UNIT, self.MOD, Path(tmp) / "cwd2")

    def test_negative_duplicated_src_and_module_mismatch_refused(self):
        import tempfile

        with tempfile.TemporaryDirectory(prefix="hsc-dup-") as tmp:
            pkg = Path(tmp) / "base-pkg"
            src = pkg / "src/System/CPUTime.hsc"
            src.parent.mkdir(parents=True)
            src.write_text("-- fake .hsc bytes\n", encoding="utf-8")
            with self.assertRaises(ValueError):
                _prepare_hsc_relative_source(
                    src, pkg, "base-4.22.0.0", "System.CPUTime",
                    Path(tmp) / "cwd1")
            tpkg, _tsrc = self._tarball_pkg(Path(tmp) / "co")
            wrong = tpkg / "Elsewhere/FilePath.hsc"
            wrong.parent.mkdir(parents=True)
            wrong.write_text("-- wrong stem\n", encoding="utf-8")
            with self.assertRaises(ValueError):
                _prepare_hsc_relative_source(
                    wrong, tpkg, self.UNIT, self.MOD, Path(tmp) / "cwd2")

    def test_negative_staged_directory_and_file_components_refused(self):
        import tempfile

        with tempfile.TemporaryDirectory(prefix="hsc-stage-") as tmp:
            pkg, src = self._tarball_pkg(Path(tmp) / "co")
            cwd_dir = Path(tmp) / "cwd-dir"
            (cwd_dir / self.REL).mkdir(parents=True)
            with self.assertRaises(ValueError):
                _prepare_hsc_relative_source(src, pkg, self.UNIT, self.MOD,
                                             cwd_dir)
            cwd_file = Path(tmp) / "cwd-file"
            cwd_file.mkdir(parents=True)
            (cwd_file / "libraries").write_text(
                "not a directory\n", encoding="utf-8")
            with self.assertRaises(ValueError):
                _prepare_hsc_relative_source(src, pkg, self.UNIT, self.MOD,
                                             cwd_file)
            not_cwd = Path(tmp) / "not-a-cwd"
            not_cwd.write_text("not a directory\n", encoding="utf-8")
            with self.assertRaises(ValueError):
                _prepare_hsc_relative_source(src, pkg, self.UNIT, self.MOD,
                                             not_cwd)

    def test_regression_invoke_hsc2hs_mocked_argv_replaces_stale(self):
        import tempfile

        with tempfile.TemporaryDirectory(prefix="hsc-invoke-") as tmp:
            pkg, src = self._tarball_pkg(Path(tmp) / "co")
            cwd_root = Path(tmp) / "cwd"
            _cwd, hsc_rel = _prepare_hsc_relative_source(
                src, pkg, self.UNIT, self.MOD, cwd_root)
            tool = Path(tmp) / "tool/hsc2hs"
            tool.parent.mkdir(parents=True)
            tool.write_text("#!/bin/sh\n", encoding="utf-8")
            tool.chmod(0o755)
            template = Path(tmp) / "template-hsc.h"
            template.write_text("-- template\n", encoding="utf-8")
            gen = Path(tmp) / "gen/FilePath.hs"
            gen.parent.mkdir(parents=True)
            gen.write_text("-- stale earlier output\n", encoding="utf-8")
            argv = [str(tool.resolve()),
                    "--template=%s" % template.resolve(),
                    "-I%s" % tmp, str(hsc_rel), "-o", str(gen)]
            calls = []

            def fake_run(argv_, **kw):
                calls.append((list(argv_), dict(kw)))
                Path(argv_[argv_.index("-o") + 1]).write_text(
                    "-- generated\n", encoding="utf-8")
                return mock.Mock(returncode=0)

            with mock.patch("build_testsuite_closure.subprocess.run",
                            side_effect=fake_run):
                _invoke_hsc2hs(argv, gen, cwd=str(cwd_root))
            self.assertEqual(len(calls), 1)
            recorded, kw = calls[0]
            self.assertEqual(recorded, argv)
            self.assertTrue(Path(recorded[0]).is_absolute())
            self.assertEqual(recorded[-3:],
                             [str(hsc_rel), "-o", str(gen)])
            self.assertEqual(kw["cwd"], str(cwd_root))
            self.assertTrue(kw["check"])
            self.assertTrue(kw["capture_output"])
            self.assertTrue(kw["text"])
            self.assertEqual(kw["timeout"], 300)
            self.assertEqual(gen.read_text(encoding="utf-8"),
                             "-- generated\n")

    def test_negative_invoke_failures_drop_output_and_refuse(self):
        import subprocess
        import tempfile

        def fake_run(mode):
            def run(argv_, **_kw):
                if mode in ("called", "timeout"):
                    Path(argv_[-1]).write_text(
                        "-- partial output\n", encoding="utf-8")
                if mode == "called":
                    raise subprocess.CalledProcessError(
                        3, argv_, stderr="boom")
                if mode == "timeout":
                    raise subprocess.TimeoutExpired(argv_[0], 300, stderr=b"timeout")
                if mode == "oserror":
                    raise FileNotFoundError("no such tool")
                return mock.Mock(returncode=0)
            return run

        with tempfile.TemporaryDirectory(prefix="hsc-invoke-neg-") as tmp:
            gen = Path(tmp) / "gen/FilePath.hs"
            gen.parent.mkdir(parents=True)
            argv = [str(Path(tmp) / "hsc2hs"), "input.hsc", "-o", str(gen)]
            for mode in ("called", "timeout", "oserror", "no-output"):
                with self.subTest(mode=mode):
                    gen.write_text("-- stale\n", encoding="utf-8")
                    with mock.patch(
                            "build_testsuite_closure.subprocess.run",
                            side_effect=fake_run(mode)):
                        with self.assertRaises(ValueError):
                            _invoke_hsc2hs(argv, gen, cwd=tmp)
                    self.assertFalse(gen.exists())

    def test_find_hsc2hs_relative_override_resolves_validated(self):
        import tempfile

        with tempfile.TemporaryDirectory(prefix="hsc-find-") as tmp:
            fake = Path(tmp) / "bin/hsc2hs"
            fake.parent.mkdir(parents=True)
            fake.write_text("#!/bin/sh\n", encoding="utf-8")
            fake.chmod(0o755)
            old_cwd = Path.cwd()
            try:
                os.chdir(tmp)
                with mock.patch.dict(os.environ,
                                     {"HSC2HS_BIN": "bin/hsc2hs"}):
                    found = _find_hsc2hs()
                self.assertEqual(found, fake.resolve())
                self.assertTrue(found.is_absolute())
                fake.chmod(0o644)
                with mock.patch.dict(os.environ,
                                     {"HSC2HS_BIN": "bin/hsc2hs"}):
                    rejected = _find_hsc2hs()
                self.assertNotEqual(rejected, fake.resolve())
            finally:
                os.chdir(old_cwd)

    def test_fingerprint_hashes_hsc2hs_tool_and_template_identity(self):
        import tempfile

        with tempfile.TemporaryDirectory(prefix="hsc-fp-") as tmp:
            exe = Path(tmp) / "ghc"
            exe.write_text("exe\n", encoding="utf-8")
            lib = Path(tmp) / "lib"
            lib.mkdir(parents=True)
            (lib / "settings").write_text("settings\n", encoding="utf-8")
            tool = Path(tmp) / "hsc2hs"
            tool.write_text("tool-v1\n", encoding="utf-8")
            tool.chmod(0o755)
            template = Path(tmp) / "template-hsc.h"
            template.write_text("template-v1\n", encoding="utf-8")
            fp1 = unified_producer_fingerprint(
                exe, lib, hsc2hs_bin=tool, hsc_template=template)
            self.assertIsNotNone(fp1)
            self.assertEqual(fp1, unified_producer_fingerprint(
                exe, lib, hsc2hs_bin=tool, hsc_template=template))
            tool.write_text("tool-v2\n", encoding="utf-8")
            self.assertNotEqual(fp1, unified_producer_fingerprint(
                exe, lib, hsc2hs_bin=tool, hsc_template=template))
            tool.write_text("tool-v1\n", encoding="utf-8")
            template.write_text("template-v2\n", encoding="utf-8")
            self.assertNotEqual(fp1, unified_producer_fingerprint(
                exe, lib, hsc2hs_bin=tool, hsc_template=template))
            template.write_text("template-v1\n", encoding="utf-8")
            self.assertNotEqual(fp1, unified_producer_fingerprint(
                exe, lib, hsc2hs_bin=Path(tmp) / "absent-hsc2hs",
                hsc_template=template))

    def test_fingerprint_domain_invalidates_absolute_path_stamp(self):
        text = (ROOT / "scripts/build_testsuite_closure.py").read_text(
            encoding="utf-8"
        )
        self.assertIn('b"closure-frontend-exe-unified-4\\0"', text)
        self.assertNotIn('b"closure-frontend-exe-unified-3\\0"', text)

    # Note [hsc retry salvage] triad: the fail-fast batch generation
    # path aborted every per-module retry at the first bad `.hsc`
    # sibling (retries pass the full unit as gen_specs), so a good
    # module could never be salvaged on a host missing a generated
    # header/tool. The helper under test is the exact generation loop
    # `_build_oot_batch` runs for both the batch and each retry.

    def _preprocess_fixture(self, tmp: str, failing_parts: set) -> dict:
        pkg = Path(tmp) / "pkg"
        specs = {
            "Bad.Module": ("Bad.Module.jstg.json", self.UNIT, pkg,
                           "Bad.Module"),
            "Good.Module": ("Good.Module.jstg.json", self.UNIT, pkg,
                            "Good.Module"),
        }
        gen_root = Path(tmp) / "gen-root"
        gen_root.mkdir(parents=True)
        calls: list = []

        def fake_invoke(argv, gen, cwd=None):
            calls.append(Path(gen))
            if Path(gen).parts[len(gen_root.parts)] in failing_parts:
                # Partial output left behind, as a real tool may:
                # strict cleanup must discard it, never reuse it.
                Path(gen).write_text("-- partial\n", encoding="utf-8")
                raise ValueError("hsc2hs failed for %s: boom" % gen)
            Path(gen).write_text("-- generated\n", encoding="utf-8")

        def fake_source(root, _unit, mod):
            return Path(root) / (mod.replace(".", "/") + ".hsc")

        def fake_prepare(_src, _root, _unit, mod, cwd_root):
            return (Path(cwd_root),
                    Path("libraries/unix")
                    / (mod.replace(".", "/") + ".hsc"))

        patches = [
            mock.patch("build_testsuite_closure._invoke_hsc2hs",
                       side_effect=fake_invoke),
            mock.patch("build_testsuite_closure._oot_module_source",
                       side_effect=fake_source),
            mock.patch("build_testsuite_closure._prepare_hsc_relative_source",
                       side_effect=fake_prepare),
            mock.patch("build_testsuite_closure._unit_cabal_macros",
                       return_value=None),
        ]
        return {"specs": specs, "gen_root": gen_root, "calls": calls,
                "patches": patches, "tool": Path(tmp) / "hsc2hs"}

    def _run_preprocess(self, fx: dict, gen_mods: list,
                          required_mods: set) -> None:
        for patch in fx["patches"]:
            patch.start()
        try:
            _preprocess_hsc_modules(
                [fx["specs"][mod] for mod in gen_mods],
                unit_id=self.UNIT, gen_root=fx["gen_root"],
                hsc2hs=fx["tool"], template=None, inc_dirs=[],
                required_mods=required_mods)
        finally:
            for patch in fx["patches"]:
                patch.stop()

    def _gen(self, fx: dict, mod: str) -> Path:
        return fx["gen_root"] / (mod.replace(".", "/") + ".hs")

    def test_regression_retry_skips_failed_optional_sibling(self):
        # Failing-first shape: bad sibling first in gen_specs (the
        # retry poisoning order), target required, sibling optional.
        import tempfile

        with tempfile.TemporaryDirectory(prefix="hsc-salvage-") as tmp:
            fx = self._preprocess_fixture(tmp, {"Bad"})
            self._run_preprocess(
                fx, ["Bad.Module", "Good.Module"], {"Good.Module"})
            # Both modules were attempted; the bad sibling's partial
            # output was discarded and the good target generated.
            self.assertEqual(
                [self._gen(fx, m) for m in ("Bad.Module", "Good.Module")],
                fx["calls"])
            self.assertFalse(self._gen(fx, "Bad.Module").exists())
            self.assertEqual(
                self._gen(fx, "Good.Module").read_text(encoding="utf-8"),
                "-- generated\n")

    def test_positive_all_generated_on_batch_and_retry(self):
        import tempfile

        with tempfile.TemporaryDirectory(prefix="hsc-salvage-pos-") as tmp:
            fx = self._preprocess_fixture(tmp, set())
            # Full batch: every module required, all generate.
            self._run_preprocess(
                fx, ["Bad.Module", "Good.Module"],
                {"Bad.Module", "Good.Module"})
            for mod in ("Bad.Module", "Good.Module"):
                self.assertEqual(
                    self._gen(fx, mod).read_text(encoding="utf-8"),
                    "-- generated\n")

    def test_negative_batch_failure_fails_closed_full_set(self):
        import tempfile

        with tempfile.TemporaryDirectory(prefix="hsc-salvage-batch-") as tmp:
            fx = self._preprocess_fixture(tmp, {"Bad"})
            with self.assertRaises(ValueError):
                self._run_preprocess(
                    fx, ["Good.Module", "Bad.Module"],
                    {"Bad.Module", "Good.Module"})
            # No stale/partial output for the failed module survives.
            self.assertFalse(self._gen(fx, "Bad.Module").exists())

    def test_negative_retry_target_failure_fails(self):
        import tempfile

        with tempfile.TemporaryDirectory(prefix="hsc-salvage-neg-") as tmp:
            fx = self._preprocess_fixture(tmp, {"Bad"})
            with self.assertRaises(ValueError):
                self._run_preprocess(
                    fx, ["Bad.Module", "Good.Module"], {"Bad.Module"})
            self.assertFalse(self._gen(fx, "Bad.Module").exists())
            # Target failure aborts before the sibling is attempted.
            self.assertEqual(fx["calls"], [self._gen(fx, "Bad.Module")])

    def test_hsc_retry_salvage_wiring_in_build_oot_batch(self):
        text = (ROOT / "scripts/build_testsuite_closure.py").read_text(
            encoding="utf-8"
        )
        start = text.index("def _build_oot_batch(")
        segment = text[start:text.index("def _build_in_tree_batch(", start)]
        # Required set is exactly this invocation's batch targets:
        # whole unit for a batch, the single spec for a retry.
        self.assertIn(
            "required_mods={mod for _o, _u, _r, mod in batch}", segment)
        # Both actual retry call sites pass the full unit for
        # generation while targeting one module.
        self.assertIn(
            "_build_oot_batch(unit_id, [spec], gen_specs=batch)", text)
        self.assertIn(
            "_build_oot_batch(_u, [spec], gen_specs=_b)", text)


if __name__ == "__main__":
    unittest.main()
