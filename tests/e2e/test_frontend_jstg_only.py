# SPDX-License-Identifier: Apache-2.0
# Port source: root-vector-producer@1d0507b5
# (tests/e2e/test_frontend_jstg_only.py + tests/e2e/fixtures/jstg-only/).
# Port binding: 3664f7bb.
"""The explicit JSTG-only mode captures vector STG without native lowering."""
from __future__ import annotations

import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402
from jstg2.validate import validate  # noqa: E402

FIXTURES = ROOT / "tests" / "e2e" / "fixtures" / "jstg-only"
LEVELS = ("-O0", "-O1")
MODULES = ("JstgOnlyVectorLib.hs", "JstgOnlyEntry.hs", "JstgOnlyCaller.hs")
TIMEOUT = 120


def frontend() -> Path:
    override = os.environ.get("GHC_JVM_FRONTEND_BIN", "")
    return Path(override) if override else ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"


class JstgOnlyProducer(unittest.TestCase):
    def test_multimodule_wide_vector_exports_at_both_optimization_levels(self) -> None:
        executable = frontend()
        self.assertTrue(executable.is_file(), f"missing frontend: {executable}")
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                work = Path(tmp)
                source = work / "src"
                source.mkdir()
                for name in MODULES:
                    shutil.copyfile(FIXTURES / name, source / name)
                jstg = work / "jstg"
                output = work / "ghc-output"
                result = procgroup.run(
                    [str(executable), "--jstg-only", "--jstg-out", str(jstg),
                     *([level, "-shared", "-no-link"] if level == "-O1" else [level, "-no-link"]),
                     "-outputdir", str(output), *MODULES],
                    cwd=source, capture_output=True, text=True, timeout=TIMEOUT)
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertIn("wrote 3 documents", result.stderr)
                documents = sorted(jstg.glob("*.jstg.json"))
                self.assertEqual([p.name for p in documents], [
                    "JstgOnlyCaller.jstg.json", "JstgOnlyEntry.jstg.json",
                    "JstgOnlyVectorLib.jstg.json"])
                for path in documents:
                    data = path.read_bytes()
                    self.assertEqual(validate(data), [], path.name)
                    document = json.loads(data)
                    self.assertIn("interface", document)
                    self.assertIn("hash", document["interface"])
                    self.assertEqual(len(document["interface"]["hash"]), 32)
                entry_doc = json.loads((jstg / "JstgOnlyEntry.jstg.json").read_bytes())
                self.assertIn("JstgOnlyVectorLib",
                              [item["module"] for item in entry_doc["interface"]["imports"]])
                vector_doc = json.loads((jstg / "JstgOnlyVectorLib.jstg.json").read_bytes())
                caller_doc = json.loads((jstg / "JstgOnlyCaller.jstg.json").read_bytes())
                self.assertEqual(caller_doc["producer"]["frontend"],
                                 "ghc-jvm-frontend 0.1 (conservative-jstg-only)")
                vector_hash = vector_doc["interface"]["hash"]
                self.assertIn(
                    {"module": "JstgOnlyVectorLib", "hash": vector_hash},
                    caller_doc["interface"]["imports"])
                imported = [item for item in caller_doc["externals"]
                            if item["id"].get("name") == "loadVector"]
                self.assertEqual(len(imported), 1)
                # GHC omits all interface pragmas at O0 by default. Bind the
                # exact pinned profile flags before checking the imported Id.
                omit_pragmas = "Opt_OmitInterfacePragmas" in caller_doc["opt_flags"]
                ignore_pragmas = "Opt_IgnoreInterfacePragmas" in caller_doc["opt_flags"]
                self.assertEqual(omit_pragmas, level == "-O0")
                self.assertEqual(ignore_pragmas, level == "-O0")
                self.assertEqual(imported[0]["lf"],
                                 "absent" if level == "-O0" else "function")
                self.assertEqual(imported[0]["arity"], 0 if level == "-O0" else 2)
                self.assertNotIn("dead_end", imported[0])
                call_vector_rhs = [
                    binding["rhs"]
                    for group in caller_doc["bindings"]
                    for binding in group.get("binds", [])
                    if binding["binder"]["id"].get("name") == "callVector"]
                self.assertEqual(len(call_vector_rhs), 1)
                call_vector = call_vector_rhs[0]
                self.assertEqual(call_vector.get("type_reps"), ["vec:16:int8"])
                self.assertEqual(call_vector["body"]["e"], "app")
                self.assertEqual(call_vector["body"]["fun"], imported[0]["id"])
                self.assertEqual(
                    [arg["var"] for arg in call_vector["body"]["args"]],
                    [arg["id"] for arg in call_vector["args"]])
                self.assertEqual([arg["reps"] for arg in call_vector["args"]],
                                 [["unlifted"], ["int"]])
                vector_doc = (jstg / "JstgOnlyVectorLib.jstg.json").read_text()
                for primop in ("indexInt8X16Array#", "indexInt8X32Array#",
                               "indexInt16X32Array#"):
                    self.assertIn(primop, vector_doc)

    def test_optional_vs_normal_route_imported_bottom_and_empty_case(self) -> None:
        executable = frontend()
        self.assertTrue(executable.is_file(), f"missing frontend: {executable}")
        modules = ("JstgOnlyBottomLib.hs", "JstgOnlyBottomCaller.hs")

        def rhs_named(document: dict, name: str) -> dict:
            matches = [
                binding["rhs"]
                for group in document["bindings"]
                for binding in group.get("binds", [])
                if binding["binder"]["id"].get("name") == name]
            self.assertEqual(len(matches), 1, f"expected one top-level {name}")
            return matches[0]

        # Both runs use the same pinned GHC/profile/source and O1 settings;
        # only the explicitly marked conservative producer route differs.
        # This records the route's metadata and empty-case shape changes; it
        # does not establish downstream consumer semantic equivalence.
        for route in ("normal", "conservative-jstg-only"):
            with self.subTest(route=route), tempfile.TemporaryDirectory() as tmp:
                work = Path(tmp)
                source = work / "src"
                source.mkdir()
                for name in modules:
                    shutil.copyfile(FIXTURES / name, source / name)
                jstg = work / "jstg"
                command = [str(executable)]
                if route == "conservative-jstg-only":
                    command.append("--jstg-only")
                command.extend([
                    "--jstg-out", str(jstg), "-O1", "-no-link",
                    "-outputdir", str(work / "ghc-output"), *modules])
                result = procgroup.run(command, cwd=source, capture_output=True,
                                       text=True, timeout=TIMEOUT)
                self.assertEqual(result.returncode, 0, result.stderr)
                lib_bytes = (jstg / "JstgOnlyBottomLib.jstg.json").read_bytes()
                caller_bytes = (jstg / "JstgOnlyBottomCaller.jstg.json").read_bytes()
                self.assertEqual(validate(lib_bytes), [])
                self.assertEqual(validate(caller_bytes), [])
                lib_doc = json.loads(lib_bytes)
                caller_doc = json.loads(caller_bytes)
                self.assertNotIn("Opt_OmitInterfacePragmas", caller_doc["opt_flags"])
                version = caller_doc["producer"]["frontend"]
                self.assertEqual(
                    version,
                    "ghc-jvm-frontend 0.1 (conservative-jstg-only)"
                    if route == "conservative-jstg-only" else "ghc-jvm-frontend 0.1")
                self.assertIn(
                    {"module": "JstgOnlyBottomLib",
                     "hash": lib_doc["interface"]["hash"]},
                    caller_doc["interface"]["imports"])

                lib_rhs = rhs_named(lib_doc, "bottoming")
                self.assertEqual(lib_rhs.get("dead_end"), True)
                # In this pinned GHC, Char# is defined with WordRep
                # (GHC.Builtin.Types.Prim.charPrimTyCon), exported as "word".
                self.assertEqual(lib_rhs.get("type_reps"), ["word"])
                imported = [item for item in caller_doc["externals"]
                            if item["id"].get("name") == "bottoming"]
                self.assertEqual(len(imported), 1)
                self.assertEqual(imported[0]["id"]["module"], "JstgOnlyBottomLib")
                self.assertEqual(imported[0]["reps"], ["lifted"])
                caller_rhs = rhs_named(caller_doc, "useBottom")
                self.assertEqual(imported[0]["lf"], "function")
                self.assertEqual(imported[0]["arity"], 1)
                self.assertEqual(imported[0].get("dead_end"), True)
                self.assertEqual(caller_rhs["body"]["e"], "case")
                self.assertEqual(caller_rhs["body"]["alts"], [])
                self.assertEqual(caller_rhs["body"]["binder"]["reps"], ["word"])
                self.assertEqual(caller_rhs["body"]["scrut"]["e"], "app")
                self.assertEqual(caller_rhs["body"]["scrut"]["fun"], imported[0]["id"])
                self.assertEqual(
                    caller_rhs["body"]["scrut"]["args"],
                    [{"var": caller_rhs["args"][0]["id"]}])

    def test_optional_lf_metadata_matches_native_top_level_shapes(self) -> None:
        executable = frontend()
        self.assertTrue(executable.is_file(), f"missing frontend: {executable}")
        modules = ("JstgOnlyLFShapesLib.hs", "JstgOnlyLFShapesCaller.hs")
        expected_lf = {
            "shapeThunk": "thunk",
            "shapeConstructor": "constructor",
            "shapeString1": "unlifted",
            "shapeRecA": "function",
            "shapeRecB": "function",
            "$wvoidAndInt": "function",
            "voidOnly": "function",
        }
        expected_arity = {
            "shapeThunk": 0,
            "shapeConstructor": 0,
            "shapeString1": 0,
            "shapeRecA": 1,
            "shapeRecB": 1,
            "$wvoidAndInt": 1,
            "voidOnly": 1,
        }

        def rhs_named(document: dict, name: str) -> dict:
            matches = [
                binding["rhs"]
                for group in document["bindings"]
                for binding in group.get("binds", [])
                if binding["binder"]["id"].get("name") == name]
            self.assertEqual(len(matches), 1, f"expected one top-level {name}")
            return matches[0]

        native_lf = None
        for route in ("normal", "conservative-jstg-only"):
            with self.subTest(route=route), tempfile.TemporaryDirectory() as tmp:
                work = Path(tmp)
                source = work / "src"
                source.mkdir()
                for name in modules:
                    shutil.copyfile(FIXTURES / name, source / name)
                jstg = work / "jstg"
                command = [str(executable)]
                if route == "conservative-jstg-only":
                    command.append("--jstg-only")
                command.extend([
                    "--jstg-out", str(jstg), "-O1", "-no-link",
                    "-outputdir", str(work / "ghc-output"), *modules])
                result = procgroup.run(command, cwd=source, capture_output=True,
                                       text=True, timeout=TIMEOUT)
                self.assertEqual(result.returncode, 0, result.stderr)
                lib_bytes = (jstg / "JstgOnlyLFShapesLib.jstg.json").read_bytes()
                caller_bytes = (jstg / "JstgOnlyLFShapesCaller.jstg.json").read_bytes()
                self.assertEqual(validate(lib_bytes), [])
                self.assertEqual(validate(caller_bytes), [])
                lib_doc = json.loads(lib_bytes)
                caller_doc = json.loads(caller_bytes)
                version = caller_doc["producer"]["frontend"]
                self.assertEqual(
                    version,
                    "ghc-jvm-frontend 0.1 (conservative-jstg-only)"
                    if route == "conservative-jstg-only" else "ghc-jvm-frontend 0.1")
                self.assertIn(
                    {"module": "JstgOnlyLFShapesLib",
                     "hash": lib_doc["interface"]["hash"]},
                    caller_doc["interface"]["imports"])
                imported = {
                    item["id"].get("name"): item
                    for item in caller_doc["externals"]
                    if item["id"].get("name") in expected_lf}
                self.assertEqual(set(imported), set(expected_lf))
                observed_lf = {name: item["lf"] for name, item in imported.items()}
                self.assertEqual(observed_lf, expected_lf)
                self.assertEqual(
                    {name: item["arity"] for name, item in imported.items()},
                    expected_arity)
                if native_lf is None:
                    native_lf = observed_lf
                else:
                    self.assertEqual(observed_lf, native_lf)

                # These post-STG shapes make the classifier inputs observable;
                # do not infer a closure kind from the source-level type.
                con_rhs = rhs_named(lib_doc, "shapeConstructor")
                self.assertEqual(con_rhs["kind"], "con")
                string_ptr_rhs = rhs_named(lib_doc, "shapeString")
                self.assertEqual(string_ptr_rhs["kind"], "con")
                self.assertEqual(string_ptr_rhs["con"]["name"], "Ptr")
                self.assertEqual(len(rhs_named(lib_doc, "shapeThunk")["args"]), 0)
                void_only_rhs = rhs_named(lib_doc, "voidOnly")
                self.assertEqual(len(void_only_rhs["args"]), 1)
                self.assertEqual(void_only_rhs["args"][0]["reps"], [])
                void_and_int_rhs = rhs_named(lib_doc, "voidAndInt")
                self.assertEqual([arg["reps"] for arg in void_and_int_rhs["args"]],
                                 [[], ["int"]])
                self.assertEqual(void_and_int_rhs["body"]["e"], "app")
                self.assertEqual(void_and_int_rhs["body"]["fun"]["name"],
                                 "$wvoidAndInt")
                rec_groups = [
                    group for group in lib_doc["bindings"]
                    if group.get("rec") is True
                    and {b["binder"]["id"].get("name") for b in group.get("binds", [])}
                    >= {"shapeRecA", "shapeRecB"}]
                self.assertEqual(len(rec_groups), 1)
                string_rows = [
                    binding for binding in lib_doc["bindings"]
                    if binding.get("kind") == "string"]
                string_row = next(
                    (row for row in string_rows
                     if row["binder"]["id"].get("name") == "shapeString1"), None)
                self.assertIsNotNone(
                    string_row,
                    "expected the Ptr payload to remain a post-STG top-level string literal")
                self.assertEqual(string_row["bytes"], "6c662d7368617065")

    def test_incompatible_mode_flags_are_rejected_before_compilation(self) -> None:
        executable = frontend()
        self.assertTrue(executable.is_file(), f"missing frontend: {executable}")
        with tempfile.TemporaryDirectory() as tmp:
            out = str(Path(tmp) / "jstg")
            no_hook = procgroup.run(
                [str(executable), "--jstg-only", "--jstg-no-hook", "--jstg-out", out,
                 "-no-link"], cwd=tmp, capture_output=True, text=True, timeout=TIMEOUT)
            self.assertEqual(no_hook.returncode, 2, no_hook.stderr)
            self.assertIn("cannot be combined", no_hook.stderr)
            no_no_link = procgroup.run(
                [str(executable), "--jstg-only", "--jstg-out", out, "-O0"],
                cwd=tmp, capture_output=True, text=True, timeout=TIMEOUT)
            self.assertEqual(no_no_link.returncode, 2, no_no_link.stderr)
            self.assertIn("explicit -no-link", no_no_link.stderr)
            shared_after_no_link = procgroup.run(
                [str(executable), "--jstg-only", "--jstg-out", out,
                 "-no-link", "-shared"], cwd=tmp, capture_output=True,
                text=True, timeout=TIMEOUT)
            self.assertEqual(shared_after_no_link.returncode, 2, shared_after_no_link.stderr)
            self.assertIn("requires effective -no-link", shared_after_no_link.stderr)
            no_codegen = procgroup.run(
                [str(executable), "--jstg-only", "--jstg-out", out,
                 "-no-link", "-fno-code"], cwd=tmp, capture_output=True,
                text=True, timeout=TIMEOUT)
            self.assertEqual(no_codegen.returncode, 2, no_codegen.stderr)
            self.assertIn("incompatible with -fno-code", no_codegen.stderr)
            cmm_lint = procgroup.run(
                [str(executable), "--jstg-only", "--jstg-out", out,
                 "-no-link", "-dcmm-lint"], cwd=tmp, capture_output=True,
                text=True, timeout=TIMEOUT)
            self.assertEqual(cmm_lint.returncode, 2, cmm_lint.stderr)
            self.assertIn("-dcmm-lint is unsupported", cmm_lint.stderr)
            template_haskell = procgroup.run(
                [str(executable), "--jstg-only", "--jstg-out", out,
                 "-no-link", "-XTemplateHaskell"], cwd=tmp, capture_output=True,
                text=True, timeout=TIMEOUT)
            self.assertEqual(template_haskell.returncode, 2, template_haskell.stderr)
            self.assertIn("Template Haskell/QuasiQuotes are unsupported",
                          template_haskell.stderr)

    def test_per_module_lint_and_template_haskell_are_refused(self) -> None:
        executable = frontend()
        self.assertTrue(executable.is_file(), f"missing frontend: {executable}")
        for module, diagnostic in (
            ("JstgOnlyLint.hs", "-dcmm-lint is unsupported"),
            ("JstgOnlyTH.hs", "Template Haskell/QuasiQuotes are unsupported"),
            ("JstgOnlyLink.hs", "requires effective -no-link"),
        ):
            with self.subTest(module=module), tempfile.TemporaryDirectory() as tmp:
                work = Path(tmp)
                source = work / "src"
                source.mkdir()
                shutil.copyfile(FIXTURES / module, source / module)
                jstg = work / "jstg"
                result = procgroup.run(
                    [str(executable), "--jstg-only", "--jstg-out", str(jstg),
                     "-O0", "-no-link", "-outputdir", str(work / "ghc-output"), module],
                    cwd=source, capture_output=True, text=True, timeout=TIMEOUT)
                self.assertEqual(result.returncode, 2, result.stderr)
                self.assertIn(diagnostic, result.stderr)
                self.assertEqual(list(jstg.glob("*.jstg.json")) if jstg.exists() else [], [])

    def test_per_module_backend_requests_are_refused(self) -> None:
        executable = frontend()
        self.assertTrue(executable.is_file(), f"missing frontend: {executable}")
        for module, diagnostics in (
            ("JstgOnlyBytecode.hs",
             ("byte-code interpreter backend", "effective -fbyte-code")),
            ("JstgOnlyLLVM.hs",
             ("refuses effective backend", "LLVM")),
            ("JstgOnlyNoCode.hs",
             ("effective no-code backend", "effective -fno-code")),
        ):
            with self.subTest(module=module), tempfile.TemporaryDirectory() as tmp:
                work = Path(tmp)
                source = work / "src"
                source.mkdir()
                shutil.copyfile(FIXTURES / module, source / module)
                jstg = work / "jstg"
                result = procgroup.run(
                    [str(executable), "--jstg-only", "--jstg-out", str(jstg),
                     "-O0", "-no-link", "-outputdir", str(work / "ghc-output"), module],
                    cwd=source, capture_output=True, text=True, timeout=TIMEOUT)
                self.assertEqual(result.returncode, 2, result.stderr)
                for diagnostic in diagnostics:
                    self.assertIn(diagnostic, result.stderr)
                self.assertEqual(list(jstg.glob("*.jstg.json")) if jstg.exists() else [], [])

    def test_frontend_failure_leaves_no_jstg_document(self) -> None:
        executable = frontend()
        self.assertTrue(executable.is_file(), f"missing frontend: {executable}")
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            source = work / "src"
            source.mkdir()
            shutil.copyfile(FIXTURES / "JstgOnlyBad.hs", source / "JstgOnlyBad.hs")
            jstg = work / "jstg"
            result = procgroup.run(
                [str(executable), "--jstg-only", "--jstg-out", str(jstg),
                 "-O0", "-no-link", "-outputdir", str(work / "ghc-output"),
                 "JstgOnlyBad.hs"], cwd=source, capture_output=True, text=True,
                timeout=TIMEOUT)
            self.assertNotEqual(result.returncode, 0)
            self.assertEqual(list(jstg.glob("*.jstg.json")) if jstg.exists() else [], [])

    def test_argv_mixed_bytecode_and_keep_modes_are_refused(self) -> None:
        executable = frontend()
        self.assertTrue(executable.is_file(), f"missing frontend: {executable}")
        for flag, diagnostic in (
            ("-fbyte-code-and-object-code", "byte-code-and-object-code"),
            ("-keep-s-files", "keep-s-files"),
            ("-keep-hc-files", "keep-hc-files"),
            ("-keep-hscpp-files", "keep-hscpp-files"),
            ("-keep-llvm-files", "keep-llvm-files"),
        ):
            with self.subTest(flag=flag), tempfile.TemporaryDirectory() as tmp:
                out = str(Path(tmp) / "jstg")
                result = procgroup.run(
                    [str(executable), "--jstg-only", "--jstg-out", out,
                     "-no-link", flag], cwd=tmp, capture_output=True,
                    text=True, timeout=TIMEOUT)
                self.assertEqual(result.returncode, 2, result.stderr)
                self.assertIn(diagnostic, result.stderr)

    def test_per_module_mixed_bytecode_and_keep_modes_are_refused(self) -> None:
        executable = frontend()
        self.assertTrue(executable.is_file(), f"missing frontend: {executable}")
        for module, diagnostic in (
            ("JstgOnlyMixedBytecode.hs", "byte-code-and-object-code"),
            ("JstgOnlyKeepS.hs", "keep-s-files"),
            ("JstgOnlyKeepHc.hs", "keep-hc-files"),
            ("JstgOnlyKeepHscpp.hs", "keep-hscpp-files"),
            ("JstgOnlyKeepLlvm.hs", "keep-llvm-files"),
        ):
            with self.subTest(module=module), tempfile.TemporaryDirectory() as tmp:
                work = Path(tmp)
                source = work / "src"
                source.mkdir()
                shutil.copyfile(FIXTURES / module, source / module)
                before = sorted(p.name for p in source.iterdir())
                jstg = work / "jstg"
                result = procgroup.run(
                    [str(executable), "--jstg-only", "--jstg-out", str(jstg),
                     "-O0", "-no-link", "-outputdir", str(work / "ghc-output"), module],
                    cwd=source, capture_output=True, text=True, timeout=TIMEOUT)
                self.assertEqual(result.returncode, 2, result.stderr)
                self.assertIn(diagnostic, result.stderr)
                self.assertEqual(list(jstg.glob("*.jstg.json")) if jstg.exists() else [], [])
                after = sorted(p.name for p in source.iterdir())
                self.assertEqual(after, before, f"refusal left files beside source: {after}")

    def test_jstg_only_writes_no_files_beside_source(self) -> None:
        executable = frontend()
        self.assertTrue(executable.is_file(), f"missing frontend: {executable}")
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            source = work / "src"
            source.mkdir()
            for name in MODULES:
                shutil.copyfile(FIXTURES / name, source / name)
            before = sorted(p.name for p in source.iterdir())
            self.assertEqual(before, sorted(MODULES))
            jstg = work / "jstg"
            result = procgroup.run(
                [str(executable), "--jstg-only", "--jstg-out", str(jstg),
                 "-O0", "-no-link", "-outputdir", str(work / "ghc-output"), *MODULES],
                cwd=source, capture_output=True, text=True, timeout=TIMEOUT)
            self.assertEqual(result.returncode, 0, result.stderr)
            self.assertEqual(
                sorted(p.name for p in source.iterdir()), before,
                "successful --jstg-only run must not write beside the source")
            for suffix in (".s", ".hc", ".hscpp", ".ll", ".o", ".hi", ".hie"):
                self.assertEqual(
                    list(source.glob(f"*{suffix}")), [],
                    f"artifact isolation: no *{suffix} beside source")
            self.assertEqual(len(list(jstg.glob("*.jstg.json"))), 3)
            owned = jstg / "ghc-artifacts"
            self.assertTrue(owned.is_dir(), "owned scratch must exist under --jstg-out")
            for sub in ("obj", "hi", "hie", "stub", "dump", "tmp", "hpc"):
                self.assertTrue((owned / sub).is_dir(), f"owned scratch {sub}/ missing")

    def test_cpp_pragma_tmpdir_is_refused_before_preprocessing(self) -> None:
        executable = frontend()
        self.assertTrue(executable.is_file(), f"missing frontend: {executable}")
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            source = work / "src"
            source.mkdir()
            shutil.copyfile(
                FIXTURES / "JstgOnlyCppTmpdir.hs", source / "JstgOnlyCppTmpdir.hs")
            before = sorted(p.name for p in source.iterdir())
            jstg = work / "jstg"
            result = procgroup.run(
                [str(executable), "--jstg-only", "--jstg-out", str(jstg),
                 "-O0", "-no-link", "-outputdir", str(work / "ghc-output"),
                 "JstgOnlyCppTmpdir.hs"],
                cwd=source, capture_output=True, text=True, timeout=TIMEOUT)
            self.assertEqual(result.returncode, 2, result.stderr)
            self.assertIn("refused file-args", result.stderr)
            self.assertIn("tmpdir escapes owned scratch", result.stderr)
            self.assertEqual(list(jstg.glob("*.jstg.json")) if jstg.exists() else [], [])
            self.assertEqual(
                sorted(p.name for p in source.iterdir()), before,
                "CPP+pragma tmpdir refusal must precede any preprocessing write")


if __name__ == "__main__":
    unittest.main()
