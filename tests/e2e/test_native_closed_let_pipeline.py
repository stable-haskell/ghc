#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Fresh native GHC and copied-JAR acceptance for pinned cgrun005.

Pure controls:
  python3 -B tests/e2e/test_native_closed_let_pipeline.py ClosedLetSourceControls -v

The full native/installed compiler run requires the existing admitted heavy
lease and caller-bound profiles. This test preserves the upstream source,
golden and O0 capture as independent inputs.
"""
from __future__ import annotations

import importlib.util
import json
import os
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


basics = _load("installed_cli_basics_for_closed_let", ROOT / "tests/e2e/test_native_installed_cli_basics.py")
native_reference = _load("reference_tools_for_closed_let", ROOT / "tests/e2e/native_reference_tools.py")
native_compile = _load("compiler_runner_for_closed_let", ROOT / "tests/e2e/test_native_fp_negate_pipeline.py")
common, demo = basics.common, basics.demo

FIXTURE_DIR = ROOT / "tests/e2e/fixtures/upstream-cgrun005"
SOURCE = FIXTURE_DIR / "cgrun005.hs"
GOLDEN = FIXTURE_DIR / "cgrun005.stdout"
CAPTURE_DOC = FIXTURE_DIR / "Main.jstg.json"
CAPTURE_PROVENANCE = FIXTURE_DIR / "capture.json"
LICENSE = FIXTURE_DIR / "LICENSE"
SOURCE_SHA256 = "19c9379d2a97451a1d04023a41365341444bfb9f362ab2361bdd310be271d401"
GOLDEN_SHA256 = "a3aa43b3030cfe76e261cecfcbf8b1b6935f658f603751586e78439435498fee"
DOC_SHA256 = "01dc31e549c4740fd4206167ad89f9e165ea6e0feba4cdc19652180337d7145e"
CAPTURE_SHA256 = "922beea25161f4a92a076557fb1bdc29b4cfdc0bf3a2edfd215582ebdc1d9013"
SOURCE_NAME = "cgrun005.hs"
DOC_NAME = "Main.jstg.json"
RECEIPT_NAME = "receipt.json"
LINK_NAME = "hs/main/Main.link.json"
COMPILE_TIMEOUT = 300


def _sha(data: bytes) -> str:
    return common._sha(data)


def _source(test: unittest.TestCase) -> bytes:
    test.assertEqual(_sha(SOURCE.read_bytes()), SOURCE_SHA256, "upstream cgrun005 source changed")
    return SOURCE.read_bytes()


def _capture_doc(test: unittest.TestCase) -> bytes:
    test.assertEqual(_sha(CAPTURE_DOC.read_bytes()), DOC_SHA256, "retained O0 JSTG capture changed")
    provenance = json.loads(CAPTURE_PROVENANCE.read_bytes())
    test.assertEqual(_sha(CAPTURE_PROVENANCE.read_bytes()), CAPTURE_SHA256)
    test.assertEqual(provenance.get("source_sha256"), SOURCE_SHA256)
    test.assertEqual(provenance.get("jstg_sha256"), DOC_SHA256)
    test.assertEqual(provenance.get("source_filename"), SOURCE_NAME)
    test.assertEqual(provenance.get("flags"), [
        "--jstg-out", "-O0", "-no-link", "-no-user-package-db", "-package-env",
        "-outputdir", "-i<owned source directory>", SOURCE_NAME])
    test.assertEqual(provenance.get("frontend_sha256"),
                     "2cde7f1433a471f243ed179573a1c61fd635cdec5409ae047a80a7d17b70e2e5")
    return CAPTURE_DOC.read_bytes()


def _top_bindings(doc: dict) -> list[dict]:
    return [binding for group in doc.get("bindings", []) if isinstance(group, dict)
            and group.get("kind") == "bind" for binding in group.get("binds", [])]


def _check_source_document(test: unittest.TestCase, raw: bytes, source: bytes) -> dict:
    doc = common.canonical.parse(raw)
    test.assertEqual((doc.get("format"), doc.get("version"), doc.get("opt")),
                     ("jstg", "2.2-draft", "-O0"))
    test.assertEqual(doc.get("module"), {"unit": "main", "name": "Main"})
    top = _top_bindings(doc)
    ids = [row.get("binder", {}).get("id", {}) for row in top]
    main_sat = [row for row in top if row.get("binder", {}).get("id", {}).get("name") == "main_sat"]
    test.assertEqual(len(main_sat), 1)
    owner = main_sat[0]
    owner_id = owner["binder"]["id"]
    test.assertEqual(owner_id, {"entity": "binding", "module": "Main", "name": "main_sat",
                                "ns": "v", "ord": 0, "unit": "main"})
    test.assertIs(owner["binder"].get("exported"), False)
    nested = []

    def visit_let_body(value):
        if isinstance(value, dict):
            if value.get("e") == "let":
                for binding in value.get("binds", []):
                    rhs = binding.get("rhs", {})
                    if rhs.get("kind") == "closure" and rhs.get("update") == "updatable" \
                            and rhs.get("ccs") == "current":
                        nested.append((binding.get("binder", {}).get("id", {}), rhs))
                    visit_let_body(rhs.get("body"))
                visit_let_body(value.get("body"))
            else:
                for child in value.values():
                    visit_let_body(child)
        elif isinstance(value, list):
            for child in value:
                visit_let_body(child)

    visit_let_body(owner.get("rhs", {}).get("body"))
    test.assertEqual(len(nested), 3, "source owner must retain exactly three local updatable closures")
    local_ordinals = []
    for local_id, closure in nested:
        test.assertEqual(closure.get("free"), [])
        test.assertEqual(closure.get("args"), [])
        test.assertEqual(closure.get("type_reps"), ["lifted"])
        test.assertEqual(local_id.get("entity"), "binding")
        test.assertEqual(local_id.get("name"), "main_sat")
        test.assertEqual(local_id.get("ns"), "v")
        test.assertNotIn("unit", local_id)
        test.assertNotIn("module", local_id)
        local_ordinals.append(local_id.get("ord"))
    test.assertEqual(local_ordinals, [1,3,5], "local thunk identities must retain source preorder")
    # The retained fixture's lexical local ordinals are identity payloads,
    # not top-level/module identities. No local receives a public inventory row.
    test.assertFalse(any(identity.get("name") == "main_sat" and identity.get("ord") in local_ordinals
                         for identity in ids), "local thunk was invented as a top-level binding")
    test.assertEqual(_sha(source), SOURCE_SHA256)
    return {"owner": owner_id, "top_binding_ids": ids,
            "local_thunks": 3, "local_ordinals": local_ordinals}


def _check_installed_capture(test: unittest.TestCase, capture: Path, jar: Path, source: bytes) -> dict:
    test.assertTrue(capture.is_dir() and not capture.is_symlink())
    test.assertEqual({path.name for path in capture.iterdir()}, {DOC_NAME, RECEIPT_NAME})
    doc_path, receipt_path = capture / DOC_NAME, capture / RECEIPT_NAME
    test.assertTrue(doc_path.is_file() and not doc_path.is_symlink())
    test.assertTrue(receipt_path.is_file() and not receipt_path.is_symlink())
    doc_bytes, receipt_bytes = doc_path.read_bytes(), receipt_path.read_bytes()
    test.assertLessEqual(len(doc_bytes), 1 << 20)
    test.assertEqual(_sha(doc_bytes), DOC_SHA256, "installed compiler JSTG differs from pinned O0 capture")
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
        local_rows = [row for row in rows if row.get("id", {}).get("name") == "main_sat"
                      and row.get("id", {}).get("ord") in shape["local_ordinals"]]
        test.assertEqual(local_rows, [], "private local thunks leaked as global link bindings")
        labelled = [row for row in rows if "label" in row]
        test.assertEqual(len(labelled), 3, "link metadata must expose the three source methods only")
        identities = {common.canonical.render(row.get("id")) for row in labelled}
        expected = {
            common.canonical.render(shape["owner"]),
            common.canonical.render({"entity": "binding", "module": "Main", "name": "main",
                                    "ns": "v", "unit": "main"}),
            common.canonical.render({"entity": "binding", "module": ":Main", "name": "main",
                                    "ns": "v", "unit": "main"}),
        }
        test.assertEqual(identities, expected)
        actual_labels = {(row.get("id", {}).get("module"), row.get("id", {}).get("name"),
                          row.get("label")) for row in labelled}
        test.assertEqual(actual_labels, {("Main", "main_sat", 0), ("Main", "main", 4),
                                        (":Main", "main", 5)},
                         "only the owner and two public Main entry bindings own global method labels")
        for row in labelled:
            test.assertRegex(str(row.get("label")), r"^(0|[1-9][0-9]*)$")
    return {"source_sha256": _sha(source), "doc_sha256": _sha(doc_bytes),
            "jar_sha256": _sha(jar.read_bytes())}


def _run_pipeline(test: unittest.TestCase) -> None:
    source = _source(test)
    expected = GOLDEN.read_bytes()
    test.assertEqual(_sha(expected), GOLDEN_SHA256)
    source_shape = _check_source_document(test, _capture_doc(test), source)
    pro = basics._prologue(test, "closed-let-cgrun005")
    work_names = ("native", "native-tmp", "native-home", "installed", "copy")
    work = {name: demo.fresh_work(test, f"closed-let-cgrun005-{name}-") for name in work_names}
    for path in (work["native"], work["installed"]):
        (path / SOURCE_NAME).write_bytes(source)
    native_env = basics._sealed_env(test, work["native-tmp"], work["native-home"])
    native_profile = pro.logdir / "native-reference-tools.sb"
    native_reference.build_profile(pro.profile, native_profile, ghc=basics.PINNED_GHC,
                                   expected_ghc_sha256=basics.PINNED_GHC_SHA256)
    native_bin = work["native"] / "native-cgrun005"
    jar = work["installed"] / "cgrun005.jar"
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
        "capture_provenance": CAPTURE_PROVENANCE,
        "native_reference_tools": Path(native_reference.__file__),
        "native_compiler_runner": Path(native_compile.__file__),
        "native_reference_profile": native_profile,
        "native_ghc": basics.PINNED_GHC,
        "native_source_copy": work["native"] / SOURCE_NAME,
        "installed_source_copy": work["installed"] / SOURCE_NAME,
        "sandbox_helper": Path(common.jvm_sandbox.__file__),
        "sandbox_exec": Path(common.jvm_sandbox.SANDBOX_EXEC),
        "procgroup_helper": ROOT / "scripts/procgroup.py",
        "env_helper": ROOT / "scripts/agent_env.py",
        "cpu_shell": Path("/bin/sh"),
    }
    bindings = basics._record_inputs(test, pro.logdir, files=files, commands=commands)
    record = {"native_compile": "UNRUN", "native_run": "UNRUN", "installed_compile": "UNRUN",
              "copied_jar_runs": [], "source_capture": "UNSATISFIED",
              "expected_stdout": expected.decode("ascii"), "source_shape": source_shape,
              "claim": "one pinned cgrun005 source only; no broad compatibility qualification"}
    try:
        print("[closed-let-cgrun005] compile fresh pinned native GHC reference", flush=True)
        native_build = native_compile._run_compiler(test, pro.logdir, "native-compile",
            commands["native_compile"], work["native"], COMPILE_TIMEOUT, native_env, native_profile)
        demo.retain_build(pro.logdir, "native", work["native"] / SOURCE_NAME, native_bin)
        test.assertEqual(native_build.returncode, 0, "fresh pinned native cgrun005 compile failed")
        native_run = common._run_native_oracle(test, pro.logdir / "native-run", commands["native_run"],
                                               native_bin, work["native-home"])
        test.assertIsNone(native_run.ended)
        test.assertEqual((native_run.status, native_run.stdout, native_run.stderr), (0, expected, b""),
                         "fresh native cgrun005 output differs from the protected upstream golden")
        record["native_compile"] = {"returncode": 0}
        record["native_run"] = {"returncode": 0, "stdout_sha256": _sha(native_run.stdout)}

        print("[closed-let-cgrun005] compile through installed compiler at original -O0", flush=True)
        installed_build = basics._compile(test, pro, "installed-compile", commands["installed_compile"],
                                           work["installed"])
        demo.retain_build(pro.logdir, "installed", work["installed"] / SOURCE_NAME, jar)
        demo.retain_build(pro.logdir, "capture", capture / DOC_NAME, capture / RECEIPT_NAME)
        test.assertEqual(installed_build.returncode, 0,
                         "installed cgrun005 compile failed; preserve source-bound refusal evidence")
        test.assertEqual(installed_build.stdout, b"Compiling cgrun005.hs\nLinking cgrun005.jar\n")
        compile_stderr = _compile_stderr_classification(installed_build.stderr, pro.java)
        test.assertIsNotNone(compile_stderr, "compile stderr must be empty or the exact Java alias notice")
        test.assertTrue(jar.is_file())
        captured = _check_installed_capture(test, capture, jar, source)
        record["installed_compile"] = {"returncode": 0, "stderr_classification": compile_stderr}
        record["source_capture"] = captured

        basics._place_only_jar(test, pro, jar, copied)
        common.shared._check_process_probe(test, copied.name, work["copy"], pro.env)
        for attempt in (1, 2):
            before_tmp = demo.snapshot_tree(pro.tmp)
            before_home = demo.snapshot_tree(pro.home)
            print(f"[closed-let-cgrun005] copied-only JAR launch {attempt}", flush=True)
            run = basics._run_jar(test, pro, f"copied-jar-{attempt}", commands["copied_jar_run"], work["copy"])
            record["copied_jar_runs"].append({"returncode": run.returncode,
                "stdout_sha256": _sha(run.stdout), "stderr_sha256": _sha(run.stderr)})
            test.assertEqual((run.returncode, run.stdout, run.stderr), (0, expected, b""),
                             f"copied JAR launch {attempt} differs from upstream golden")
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
        (pro.logdir / "closed-let-comparison.json").write_text(
            json.dumps(record, sort_keys=True, indent=2) + "\n", encoding="utf-8")
        basics._assert_file_bindings(test, bindings)


def _compile_stderr_classification(stderr: bytes, java: Path) -> str | None:
    if stderr == b"":
        return "empty"
    canonical = Path(java).resolve(strict=True)
    expected = f"Java alias resolves to {canonical}\n".encode("utf-8")
    if stderr == expected:
        return "java-alias-notice"
    return None


class ClosedLetSourceControls(unittest.TestCase):
    def test_pinned_source_golden_and_capture_are_bound(self) -> None:
        source = _source(self)
        self.assertEqual(GOLDEN.read_bytes(), b"196596\n")
        self.assertEqual(_sha(GOLDEN.read_bytes()), GOLDEN_SHA256)
        shape = _check_source_document(self, _capture_doc(self), source)
        self.assertEqual((shape["owner"]["name"], shape["local_thunks"], shape["local_ordinals"]),
                         ("main_sat", 3, [1,3,5]))
        self.assertEqual(_sha(LICENSE.read_bytes()), "e06c13b8a117652621781c15d622bd4c62c568307954f7136955b4b656d14ec1")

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


class NativeClosedLetPipeline(unittest.TestCase):
    def test_cgrun005_matches_fresh_native_and_two_copied_jar_runs(self) -> None:
        _run_pipeline(self)


if __name__ == "__main__":
    unittest.main()
