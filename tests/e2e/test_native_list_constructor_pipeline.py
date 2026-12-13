#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Fresh native GHC and copied-JAR acceptance for pinned cgrun004.

Pure controls:
  python3 -B tests/e2e/test_native_list_constructor_pipeline.py ListSourceControls -v

The native/installed compiler pipeline uses the existing bounded native
reference profile and installed CLI helpers. It is not run by source controls.
"""
from __future__ import annotations

import importlib.util
import json
from pathlib import Path
import sys
import tempfile
import unittest
import zipfile

ROOT = Path(__file__).resolve().parents[2]


def _load(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


basics = _load("installed_cli_basics_for_list_constructor", ROOT / "tests/e2e/test_native_installed_cli_basics.py")
native_reference = _load("reference_tools_for_list_constructor", ROOT / "tests/e2e/native_reference_tools.py")
native_compile = _load("compiler_runner_for_list_constructor", ROOT / "tests/e2e/test_native_fp_negate_pipeline.py")
common, demo = basics.common, basics.demo

FIXTURE_DIR = ROOT / "tests/e2e/fixtures/upstream-cgrun004"
SOURCE = FIXTURE_DIR / "cgrun004.hs"
GOLDEN = FIXTURE_DIR / "cgrun004.stdout"
CAPTURE_DOC = FIXTURE_DIR / "Main.jstg.json"
CAPTURE_PROVENANCE = FIXTURE_DIR / "capture.json"
EVIDENCE = FIXTURE_DIR / "evidence.json"
LICENSE = FIXTURE_DIR / "LICENSE"
SOURCE_SHA256 = "1a0213529f9a84fe5e68c128599a97da971b63c1cf7953b6fd4a80797b514aa4"
GOLDEN_SHA256 = "2e6d31a5983a91251bfae5aefa1c0a19d8ba3cf601d0e8a706b4cfa9661a6b8a"
DOC_SHA256 = "5eda5bcc7e8f11095504cd4bedfe6c6a945277ef00de7fd93bf1c08e524c3cce"
CAPTURE_SHA256 = "aeb48f70f0075d2031f1988728073145de968a1dae8f556b2b46e825888e2eac"
SOURCE_NAME = "cgrun004.hs"
DOC_NAME = "Main.jstg.json"
RECEIPT_NAME = "receipt.json"
LINK_NAME = "hs/main/Main.link.json"
COMPILE_TIMEOUT = 300


def _sha(data: bytes) -> str:
    return common._sha(data)


def _source(test: unittest.TestCase) -> bytes:
    source = SOURCE.read_bytes()
    test.assertEqual(_sha(source), SOURCE_SHA256, "pinned upstream cgrun004 source changed")
    return source


def _capture_doc(test: unittest.TestCase) -> bytes:
    raw = CAPTURE_DOC.read_bytes()
    test.assertEqual(_sha(raw), DOC_SHA256, "retained pinned O0 JSTG capture changed")
    provenance_raw = CAPTURE_PROVENANCE.read_bytes()
    test.assertEqual(_sha(provenance_raw), CAPTURE_SHA256)
    provenance = json.loads(provenance_raw)
    test.assertEqual(provenance.get("source_sha256"), SOURCE_SHA256)
    test.assertEqual(provenance.get("jstg_sha256"), DOC_SHA256)
    test.assertEqual(provenance.get("source_filename"), SOURCE_NAME)
    test.assertEqual(provenance.get("frontend_sha256"),
                     "2cde7f1433a471f243ed179573a1c61fd635cdec5409ae047a80a7d17b70e2e5")
    test.assertEqual(provenance.get("frontend_profile_sha256"),
                     "cb25088d1bb6437db086ec7e1d270bac651225159dedc1c9c7854559476e3ac4")
    test.assertEqual(provenance.get("flags"), [
        "--jstg-out", "-O0", "-no-link", "-no-user-package-db", "-package-env", "-",
        "-outputdir", "<owned work>/ghc", "-i<owned work>/source", SOURCE_NAME])
    return raw


def _top_bindings(doc: dict) -> list[dict]:
    return [binding for group in doc.get("bindings", []) if isinstance(group, dict)
            and group.get("kind") == "bind" for binding in group.get("binds", [])]


def _binding_identity(binding: dict) -> tuple[str | None, str | None, str | None, int | None]:
    ident = binding.get("id", {})
    return ident.get("unit"), ident.get("module"), ident.get("name"), ident.get("ord")


def _check_source_document(test: unittest.TestCase, raw: bytes, source: bytes) -> dict:
    doc = common.canonical.parse(raw)
    test.assertEqual((doc.get("format"), doc.get("version"), doc.get("opt")),
                     ("jstg", "2.2-draft", "-O0"))
    test.assertEqual(doc.get("module"), {"unit": "main", "name": "Main"})
    top = _top_bindings(doc)
    source_owner = [row for row in top
                    if _binding_identity(row.get("binder", {})) == ("main", "Main", "main_sat", 0)]
    test.assertEqual(len(source_owner), 1)
    owner = source_owner[0]
    owner_id = owner["binder"]["id"]
    test.assertIs(owner["binder"].get("exported"), False)
    rhs = owner.get("rhs", {})
    test.assertEqual((rhs.get("kind"), rhs.get("update"), rhs.get("ccs"), rhs.get("free"), rhs.get("args"),
                      rhs.get("type_reps")), ("closure", "updatable", "caf", [], [], ["lifted"]))
    expression = rhs.get("body")
    locals_seen: list[dict] = []
    previous_head = None
    previous_list = None
    values: list[str] = []
    for index in range(18):
        test.assertIsInstance(expression, dict)
        test.assertEqual((expression.get("e"), expression.get("rec")), ("let", False))
        bindings = expression.get("binds", [])
        test.assertEqual(len(bindings), 1)
        binding = bindings[0]
        local_id = binding.get("binder", {}).get("id", {})
        test.assertEqual(binding.get("binder", {}).get("reps"), ["lifted"])
        test.assertNotIn("unit", local_id)
        test.assertNotIn("module", local_id)
        test.assertEqual(local_id.get("ord"), index)
        cell_rhs = binding.get("rhs", {})
        test.assertEqual(cell_rhs.get("ccs"), "current")
        test.assertEqual(cell_rhs.get("kind"), "con")
        args = cell_rhs.get("args", [])
        if index % 2 == 0:
            value = str(index // 2 + 1)
            test.assertEqual(cell_rhs.get("con", {}).get("name"), "I#")
            test.assertEqual(len(args), 1)
            test.assertEqual(args[0].get("lit"), {"l": "number", "type": "int", "value": value})
            previous_head = local_id
            values.append(value)
        else:
            test.assertEqual(cell_rhs.get("con", {}).get("name"), ":")
            test.assertEqual(len(args), 2)
            test.assertEqual(args[0].get("var"), previous_head)
            expected_tail = ({"entity": "binding", "module": "GHC.Internal.Types", "name": "[]",
                              "ns": "v", "unit": "ghc-internal"}
                             if previous_list is None else previous_list)
            test.assertEqual(args[1].get("var"), expected_tail)
            previous_list = local_id
        locals_seen.append(local_id)
        expression = expression.get("body")
    test.assertEqual(values, [str(n) for n in range(1, 10)])
    test.assertEqual(expression.get("e"), "app")
    test.assertEqual(expression.get("fun", {}).get("module"), "GHC.Internal.Data.Foldable")
    test.assertEqual(expression.get("fun", {}).get("name"), "length")
    args = expression.get("args", [])
    test.assertEqual(len(args), 2)
    test.assertEqual(args[0].get("var", {}).get("name"), "$fFoldableList")
    test.assertEqual(args[0].get("var", {}).get("module"), "GHC.Internal.Data.Foldable")
    test.assertEqual(args[1].get("var"), previous_list)
    test.assertEqual(_sha(source), SOURCE_SHA256)
    return {"owner": owner_id, "local_constructors": locals_seen,
            "source_values": values, "top_binding_ids": [row.get("binder", {}).get("id", {}) for row in top]}


def _check_installed_capture(test: unittest.TestCase, capture: Path, jar: Path, source: bytes) -> dict:
    test.assertTrue(capture.is_dir() and not capture.is_symlink())
    test.assertEqual({path.name for path in capture.iterdir()}, {DOC_NAME, RECEIPT_NAME})
    doc_path, receipt_path = capture / DOC_NAME, capture / RECEIPT_NAME
    test.assertTrue(doc_path.is_file() and not doc_path.is_symlink())
    test.assertTrue(receipt_path.is_file() and not receipt_path.is_symlink())
    doc_bytes, receipt_bytes = doc_path.read_bytes(), receipt_path.read_bytes()
    test.assertLessEqual(len(doc_bytes), 1 << 20)
    test.assertEqual(_sha(doc_bytes), DOC_SHA256, "installed compiler JSTG differs from captured O0 source")
    receipt = json.loads(receipt_bytes)
    test.assertEqual(set(receipt), {"schema_version", "phase", "source_sha256", "jstg_sha256", "jar_sha256"})
    test.assertEqual((receipt.get("schema_version"), receipt.get("phase")), (1, "assembled"))
    test.assertEqual(receipt.get("source_sha256"), _sha(source))
    test.assertEqual(receipt.get("jstg_sha256"), _sha(doc_bytes))
    test.assertEqual(receipt.get("jar_sha256"), _sha(jar.read_bytes()))
    shape = _check_source_document(test, doc_bytes, source)
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        test.assertIn(LINK_NAME, names)
        link = json.loads(archive.read(LINK_NAME))
        test.assertEqual((link.get("format"), link.get("version"), link.get("unit"), link.get("module")),
                         ("ghc-jvm-link", 3, "main", "Main"))
        rows = link.get("bindings")
        test.assertIsInstance(rows, list)
        global_ids = {common.canonical.render(identity) for identity in shape["top_binding_ids"]}
        labeled = [row for row in rows if "label" in row]
        test.assertTrue(labeled, "compiled module has no labeled source method entries")
        for row in labeled:
            identity = row.get("id", {})
            test.assertIn(common.canonical.render(identity), global_ids,
                          "local constructor identities must not become global link bindings")
            test.assertRegex(str(row.get("label")), r"^(0|[1-9][0-9]*)$")
        local_keys = {(row.get("name"), row.get("ord")) for row in shape["local_constructors"]}
        test.assertFalse(any(row.get("id", {}).get("unit") is None
                             and row.get("id", {}).get("module") is None
                             and (row.get("id", {}).get("name"), row.get("id", {}).get("ord")) in local_keys
                             for row in rows), "local list cells leaked into global link metadata")
    return {"source_sha256": _sha(source), "doc_sha256": _sha(doc_bytes),
            "jar_sha256": _sha(jar.read_bytes())}


def _compile_stderr_classification(stderr: bytes, java: Path) -> str | None:
    if stderr == b"":
        return "empty"
    canonical = Path(java).resolve(strict=True)
    expected = f"Java alias resolves to {canonical}\n".encode("utf-8")
    if stderr == expected:
        return "java-alias-notice"
    return None


def _run_pipeline(test: unittest.TestCase) -> None:
    source = _source(test)
    expected = GOLDEN.read_bytes()
    test.assertEqual(_sha(expected), GOLDEN_SHA256)
    test.assertEqual(expected, b"9\n")
    capture_doc = _capture_doc(test)
    source_shape = _check_source_document(test, capture_doc, source)
    pro = basics._prologue(test, "list-constructor-cgrun004")
    work_names = ("native", "native-tmp", "native-home", "installed", "copy")
    work = {name: demo.fresh_work(test, f"list-cgrun004-{name}-") for name in work_names}
    for path in (work["native"], work["installed"]):
        (path / SOURCE_NAME).write_bytes(source)
    native_env = basics._sealed_env(test, work["native-tmp"], work["native-home"])
    native_profile = pro.logdir / "native-reference-tools.sb"
    native_reference.build_profile(pro.profile, native_profile, ghc=basics.PINNED_GHC,
                                   expected_ghc_sha256=basics.PINNED_GHC_SHA256)
    native_bin = work["native"] / "native-cgrun004"
    jar = work["installed"] / "cgrun004.jar"
    copied = work["copy"] / jar.name
    capture = work["installed"] / "capture"
    test.assertFalse(capture.exists() or capture.is_symlink())
    commands = {
        "native_compile": [str(basics.PINNED_GHC), "+RTS", "-M384m", "-RTS", "-O0", "-rtsopts",
                           SOURCE_NAME, "-o", str(native_bin)],
        "native_run": [str(native_bin), "+RTS", "-M384m", "-RTS"],
        "installed_compile": [str(pro.cli), "+RTS", "-M384m", "-RTS", "-O0",
                              "--save-main-jstg", str(capture), SOURCE_NAME],
        "copied_jar_run": [str(pro.java), "-Xmx1g", "-XX:ActiveProcessorCount=4", "-jar", str(copied)],
    }
    files = basics._stable_files(pro) | {
        "test": Path(__file__), "source": SOURCE, "upstream_stdout": GOLDEN,
        "upstream_license": LICENSE, "pinned_jstg": CAPTURE_DOC,
        "capture_provenance": CAPTURE_PROVENANCE, "case_evidence": EVIDENCE,
        "native_reference_tools": Path(native_reference.__file__),
        "native_compiler_runner": Path(native_compile.__file__),
        "native_reference_profile": native_profile, "native_ghc": basics.PINNED_GHC,
        "native_source_copy": work["native"] / SOURCE_NAME,
        "installed_source_copy": work["installed"] / SOURCE_NAME,
        "sandbox_helper": Path(common.jvm_sandbox.__file__),
        "sandbox_exec": Path(common.jvm_sandbox.SANDBOX_EXEC),
        "procgroup_helper": ROOT / "scripts/procgroup.py", "env_helper": ROOT / "scripts/agent_env.py",
        "cpu_shell": Path("/bin/sh"),
    }
    bindings = basics._record_inputs(test, pro.logdir, files=files, commands=commands)
    record = {"native_compile": "UNRUN", "native_run": "UNRUN", "installed_compile": "UNRUN",
              "copied_jar_runs": [], "source_capture": "UNSATISFIED",
              "expected_stdout": expected.decode("ascii"), "source_shape": source_shape,
              "claim": "one pinned cgrun004 source only; no broad compatibility qualification"}
    try:
        print("[list-cgrun004] compile fresh pinned native GHC reference", flush=True)
        native_build = native_compile._run_compiler(test, pro.logdir, "native-compile",
            commands["native_compile"], work["native"], COMPILE_TIMEOUT, native_env, native_profile)
        demo.retain_build(pro.logdir, "native", work["native"] / SOURCE_NAME, native_bin)
        test.assertEqual(native_build.returncode, 0, "fresh pinned native cgrun004 compile failed")
        native_run = common._run_native_oracle(test, pro.logdir / "native-run", commands["native_run"],
                                               native_bin, work["native-home"])
        test.assertIsNone(native_run.ended)
        test.assertEqual((native_run.status, native_run.stdout, native_run.stderr), (0, expected, b""),
                         "fresh native cgrun004 output differs from protected upstream golden")
        record["native_compile"] = {"returncode": 0}
        record["native_run"] = {"returncode": 0, "stdout_sha256": _sha(native_run.stdout)}

        print("[list-cgrun004] compile through installed compiler at original -O0", flush=True)
        installed_build = basics._compile(test, pro, "installed-compile", commands["installed_compile"],
                                           work["installed"])
        demo.retain_build(pro.logdir, "installed", work["installed"] / SOURCE_NAME, jar)
        demo.retain_build(pro.logdir, "capture", capture / DOC_NAME, capture / RECEIPT_NAME)
        test.assertEqual(installed_build.returncode, 0,
                         "installed cgrun004 compile failed; preserve source-bound refusal evidence")
        test.assertEqual(installed_build.stdout, b"Compiling cgrun004.hs\nLinking cgrun004.jar\n")
        compile_stderr = _compile_stderr_classification(installed_build.stderr, pro.java)
        test.assertIsNotNone(compile_stderr, "compile stderr must be empty or the exact canonical Java alias notice")
        test.assertTrue(jar.is_file())
        captured = _check_installed_capture(test, capture, jar, source)
        record["installed_compile"] = {"returncode": 0, "stderr_classification": compile_stderr}
        record["source_capture"] = captured

        basics._place_only_jar(test, pro, jar, copied)
        common.shared._check_process_probe(test, copied.name, work["copy"], pro.env)
        for attempt in (1, 2):
            before_tmp = demo.snapshot_tree(pro.tmp)
            before_home = demo.snapshot_tree(pro.home)
            print(f"[list-cgrun004] copied-only JAR launch {attempt}", flush=True)
            run = basics._run_jar(test, pro, f"copied-jar-{attempt}", commands["copied_jar_run"], work["copy"])
            record["copied_jar_runs"].append({"returncode": run.returncode,
                "stdout_sha256": _sha(run.stdout), "stderr_sha256": _sha(run.stderr)})
            test.assertEqual((run.returncode, run.stdout, run.stderr), (0, expected, b""),
                             f"copied cgrun004 JAR launch {attempt} differs from upstream golden")
            marker_ok, pids = demo.pgrep_marker(copied.name)
            test.assertTrue(marker_ok)
            test.assertEqual(pids, [], "owned copied-JAR JVM remains live")
            test.assertEqual(demo.without_jvm_admin(demo.snapshot_tree(pro.tmp) - before_tmp), [])
            test.assertEqual(demo.snapshot_tree(pro.home) - before_home, set())
            test.assertEqual(list(work["copy"].iterdir()), [copied])
            test.assertEqual(_sha(copied.read_bytes()), _sha(jar.read_bytes()))
        basics._assert_file_bindings(test, bindings)
        record["acceptance"] = "PASS"
    finally:
        (pro.logdir / "list-constructor-comparison.json").write_text(
            json.dumps(record, sort_keys=True, indent=2) + "\n", encoding="utf-8")
        basics._assert_file_bindings(test, bindings)


class ListSourceControls(unittest.TestCase):
    def test_upstream_source_golden_license_and_o0_capture_are_bound(self) -> None:
        source = _source(self)
        self.assertEqual(GOLDEN.read_bytes(), b"9\n")
        self.assertEqual(_sha(GOLDEN.read_bytes()), GOLDEN_SHA256)
        self.assertEqual(_sha(LICENSE.read_bytes()), "e06c13b8a117652621781c15d622bd4c62c568307954f7136955b4b656d14ec1")
        evidence = json.loads(EVIDENCE.read_bytes())
        self.assertEqual((evidence.get("case"), evidence.get("declaration"), evidence.get("action")),
                         ("cgrun004", "test('cgrun004', normal, compile_and_run, [''])", "normal"))
        self.assertEqual(evidence.get("ways"), {"selected": ["normal"], "all_T_extra_way": "g1",
                                                 "expected_normal_passes": 1, "expected_g1_skips": 1})
        shape = _check_source_document(self, _capture_doc(self), source)
        self.assertEqual((len(shape["local_constructors"]), shape["source_values"]),
                         (18, [str(n) for n in range(1, 10)]))

    def test_compile_notice_accepts_only_canonical_java_alias(self) -> None:
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            java = root / "jdk/bin/java"
            java.parent.mkdir(parents=True)
            java.write_bytes(b"test placeholder")
            alias = root / "java-alias"
            alias.symlink_to(java)
            notice = f"Java alias resolves to {java.resolve(strict=True)}\n".encode("utf-8")
            self.assertEqual(_compile_stderr_classification(b"", alias), "empty")
            self.assertEqual(_compile_stderr_classification(notice, alias), "java-alias-notice")
            self.assertIsNone(_compile_stderr_classification(notice + b"unexpected\n", alias))
            self.assertIsNone(_compile_stderr_classification(b"Java alias resolves to /wrong/java\n", alias))


class NativeListConstructorPipeline(unittest.TestCase):
    def test_cgrun004_matches_fresh_native_and_two_copied_jar_runs(self) -> None:
        _run_pipeline(self)


if __name__ == "__main__":
    unittest.main()
