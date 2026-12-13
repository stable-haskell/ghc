#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Fresh native GHC and copied-JAR acceptance for pinned cgrun006.

Pure controls:
  python3 -B tests/e2e/test_native_lazy_list_pipeline.py LazyListSourceControls -v

The native/installed pipeline is a bounded single-source acceptance, not a
broader Haskell compatibility claim. The full leg uses the existing caller-
bound native profile and installed-compiler lease.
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


basics = _load("installed_cli_basics_for_lazy_list", ROOT / "tests/e2e/test_native_installed_cli_basics.py")
native_reference = _load("reference_tools_for_lazy_list", ROOT / "tests/e2e/native_reference_tools.py")
native_compile = _load("compiler_runner_for_lazy_list", ROOT / "tests/e2e/test_native_fp_negate_pipeline.py")
common, demo = basics.common, basics.demo

FIXTURE_DIR = ROOT / "tests/e2e/fixtures/upstream-cgrun006"
SOURCE = FIXTURE_DIR / "cgrun006.hs"
GOLDEN = FIXTURE_DIR / "cgrun006.stdout"
CAPTURE_DOC = FIXTURE_DIR / "Main.jstg.json"
CAPTURE_PROVENANCE = FIXTURE_DIR / "capture.json"
EVIDENCE = FIXTURE_DIR / "evidence.json"
LICENSE = FIXTURE_DIR / "LICENSE"
SOURCE_SHA256 = "8ebf6f7f55e1a67a8c5694ac73b5498c8d16ebc804b2000810850ed9fe5aea82"
GOLDEN_SHA256 = "1a252402972f6057fa53cc172b52b9ffca698e18311facd0f3b06ecaaef79e17"
DOC_SHA256 = "9a306449d0b09ad8232f7a7e99669379b9030a058da16f6dda18dcd3292631b8"
CAPTURE_SHA256 = "58f76289bb736bd9b2cf300b0b685e01fd496cc6c1bb166f6b7b1b7d59d47b96"
LICENSE_SHA256 = "e06c13b8a117652621781c15d622bd4c62c568307954f7136955b4b656d14ec1"
SOURCE_NAME = "cgrun006.hs"
DOC_NAME = "Main.jstg.json"
RECEIPT_NAME = "receipt.json"
LINK_NAME = "hs/main/Main.link.json"
COMPILE_TIMEOUT = 300


def _sha(data: bytes) -> str:
    return common._sha(data)


def _source(test: unittest.TestCase) -> bytes:
    raw = SOURCE.read_bytes()
    test.assertEqual(_sha(raw), SOURCE_SHA256, "pinned upstream cgrun006 source changed")
    return raw


def _capture_doc(test: unittest.TestCase) -> bytes:
    raw = CAPTURE_DOC.read_bytes()
    test.assertEqual(_sha(raw), DOC_SHA256, "retained cgrun006 O0 capture changed")
    provenance_raw = CAPTURE_PROVENANCE.read_bytes()
    test.assertEqual(_sha(provenance_raw), CAPTURE_SHA256, "cgrun006 capture provenance changed")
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


def _identity(row: dict) -> tuple[str | None, str | None, str | None, int | None]:
    ident = row.get("id", {})
    return ident.get("unit"), ident.get("module"), ident.get("name"), ident.get("ord")


def _check_source_document(test: unittest.TestCase, raw: bytes, source: bytes) -> dict:
    doc = common.canonical.parse(raw)
    test.assertEqual((doc.get("format"), doc.get("version"), doc.get("opt")),
                     ("jstg", "2.2-draft", "-O0"))
    test.assertEqual(doc.get("module"), {"unit": "main", "name": "Main"})
    top = _top_bindings(doc)
    recursive = {common.canonical.render(binding.get("binder", {}).get("id", {})): group.get("rec")
                 for group in doc.get("bindings", []) if isinstance(group, dict)
                 and group.get("kind") == "bind" for binding in group.get("binds", [])}
    owner_rows = [row for row in top if _identity(row.get("binder", {})) ==
                  ("main", "Main", "main_sat", 0)]
    test.assertEqual(len(owner_rows), 1)
    owner = owner_rows[0]
    owner_rhs = owner.get("rhs", {})
    test.assertEqual((owner_rhs.get("kind"), owner_rhs.get("update"), owner_rhs.get("ccs"),
                      owner_rhs.get("free"), owner_rhs.get("args"), owner_rhs.get("type_reps")),
                     ("closure", "updatable", "caf", [], [], ["lifted"]))
    outer = owner_rhs.get("body", {})
    test.assertEqual((outer.get("e"), outer.get("rec")), ("let", False))
    test.assertEqual(len(outer.get("binds", [])), 1)
    private = outer["binds"][0]
    private_id = private.get("binder", {}).get("id", {})
    private_rhs = private.get("rhs", {})
    test.assertEqual((private_id, private.get("binder", {}).get("reps")),
                     ({"entity": "binding", "name": "main_sat", "ns": "v", "ord": 0}, ["lifted"]))
    test.assertEqual((private_rhs.get("kind"), private_rhs.get("update"), private_rhs.get("ccs"),
                      private_rhs.get("free"), private_rhs.get("args"), private_rhs.get("type_reps")),
                     ("closure", "updatable", "current", [], [], ["lifted"]))
    nested = private_rhs.get("body", {})
    test.assertEqual((nested.get("e"), nested.get("rec")), ("let", False))
    test.assertEqual(len(nested.get("binds", [])), 1)
    count_cell = nested["binds"][0]
    count_id = count_cell.get("binder", {}).get("id", {})
    count_rhs = count_cell.get("rhs", {})
    test.assertEqual(count_id, {"entity": "binding", "name": "main_sat", "ns": "v", "ord": 1})
    test.assertEqual(count_rhs.get("con", {}).get("name"), "I#")
    test.assertEqual(count_rhs.get("args"), [{"lit": {"l": "number", "type": "int", "value": "13"}}])
    take = nested.get("body", {})
    test.assertEqual(take.get("e"), "app")
    test.assertEqual(take.get("fun", {}).get("module"), "GHC.Internal.List")
    test.assertEqual(take.get("fun", {}).get("name"), "take")
    test.assertEqual(take.get("args"), [
        {"var": {"entity": "binding", "name": "main_sat", "ns": "v", "ord": 1}},
        {"var": {"entity": "binding", "module": "Main", "name": "ones1", "ns": "v",
                 "ord": 0, "unit": "main"}},
    ])
    tail = outer.get("body", {})
    test.assertEqual((tail.get("e"), tail.get("fun", {}).get("module"),
                      tail.get("fun", {}).get("name")),
                     ("app", "GHC.Internal.Data.Foldable", "length"))
    test.assertEqual(tail.get("args"), [
        {"var": {"entity": "binding", "module": "GHC.Internal.Data.Foldable",
                 "name": "$fFoldableList", "ns": "v", "unit": "ghc-internal"}},
        {"var": private_id},
    ])
    top_ones = [row for row in top if _identity(row.get("binder", {})) == ("main", "Main", "ones", 0)]
    top_ones1 = [row for row in top if _identity(row.get("binder", {})) == ("main", "Main", "ones1", 0)]
    test.assertEqual(len(top_ones), 1)
    test.assertEqual(top_ones[0].get("rhs", {}).get("con", {}).get("name"), "I#")
    test.assertEqual(top_ones[0].get("rhs", {}).get("args"),
                     [{"lit": {"l": "number", "type": "int", "value": "1"}}])
    test.assertEqual(len(top_ones1), 1)
    test.assertIs(recursive.get(common.canonical.render(top_ones1[0]["binder"]["id"])), True)
    test.assertEqual(top_ones1[0].get("rhs", {}).get("con", {}).get("name"), ":")
    test.assertEqual(top_ones1[0].get("rhs", {}).get("args"), [
        {"var": top_ones[0]["binder"]["id"]}, {"var": top_ones1[0]["binder"]["id"]}])
    global_id_bytes = {common.canonical.render(row.get("binder", {}).get("id", {})) for row in top}
    test.assertNotIn(common.canonical.render(private_id), global_id_bytes,
                     "private owner-local thunk must not become a module binding")
    test.assertNotIn(common.canonical.render(count_id), global_id_bytes,
                     "private count I# must not become a module binding")
    test.assertEqual(_sha(source), SOURCE_SHA256)
    return {"owner": owner["binder"]["id"], "private": private_id,
            "count_local": count_id, "cycle_head": top_ones[0]["binder"]["id"],
            "cycle_tail": top_ones1[0]["binder"]["id"],
            "top_binding_ids": [row.get("binder", {}).get("id", {}) for row in top]}


def _check_installed_capture(test: unittest.TestCase, capture: Path, jar: Path, source: bytes) -> dict:
    test.assertTrue(capture.is_dir() and not capture.is_symlink())
    test.assertEqual({path.name for path in capture.iterdir()}, {DOC_NAME, RECEIPT_NAME})
    doc_path, receipt_path = capture / DOC_NAME, capture / RECEIPT_NAME
    test.assertTrue(doc_path.is_file() and not doc_path.is_symlink())
    test.assertTrue(receipt_path.is_file() and not receipt_path.is_symlink())
    doc_bytes = doc_path.read_bytes()
    test.assertLessEqual(len(doc_bytes), 1 << 20)
    test.assertEqual(_sha(doc_bytes), DOC_SHA256, "installed compiler JSTG differs from pinned O0 capture")
    receipt = json.loads(receipt_path.read_bytes())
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
        global_ids = {common.canonical.render(ident) for ident in shape["top_binding_ids"]}
        labelled = [row for row in rows if "label" in row]
        test.assertEqual(len(labelled), 3, "link rows must expose the owner and two public entry methods")
        for row in labelled:
            self_id = common.canonical.render(row.get("id", {}))
            test.assertIn(self_id, global_ids, "private thunk or local I# leaked into global link rows")
        test.assertFalse(any(row.get("id", {}).get("name") == "main_sat"
                             and row.get("id", {}).get("ord") == 0
                             and "unit" not in row.get("id", {}) for row in rows),
                         "the local private thunk must not have an independent global row")
        static_ids = {common.canonical.render(row.get("id", {})) for row in link.get("statics", [])}
        test.assertIn(common.canonical.render(shape["cycle_head"]), static_ids)
        test.assertIn(common.canonical.render(shape["cycle_tail"]), static_ids)
    return {"source_sha256": _sha(source), "doc_sha256": _sha(doc_bytes),
            "jar_sha256": _sha(jar.read_bytes()), "static_cycle": [shape["cycle_head"], shape["cycle_tail"]]}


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
    test.assertEqual(expected, b"13\n")
    source_shape = _check_source_document(test, _capture_doc(test), source)
    pro = basics._prologue(test, "lazy-list-cgrun006")
    work_names = ("native", "native-tmp", "native-home", "installed", "copy")
    work = {name: demo.fresh_work(test, f"lazy-list-cgrun006-{name}-") for name in work_names}
    for path in (work["native"], work["installed"]):
        (path / SOURCE_NAME).write_bytes(source)
    native_env = basics._sealed_env(test, work["native-tmp"], work["native-home"])
    native_profile = pro.logdir / "native-reference-tools.sb"
    native_reference.build_profile(pro.profile, native_profile, ghc=basics.PINNED_GHC,
                                   expected_ghc_sha256=basics.PINNED_GHC_SHA256)
    native_bin = work["native"] / "native-cgrun006"
    jar = work["installed"] / "cgrun006.jar"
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
              "claim": "one pinned cgrun006 O0 source only; no broader compatibility claim"}
    try:
        print("[lazy-list-cgrun006] compile fresh pinned native GHC reference", flush=True)
        native_build = native_compile._run_compiler(test, pro.logdir, "native-compile",
            commands["native_compile"], work["native"], COMPILE_TIMEOUT, native_env, native_profile)
        demo.retain_build(pro.logdir, "native", work["native"] / SOURCE_NAME, native_bin)
        test.assertEqual(native_build.returncode, 0, "fresh pinned native cgrun006 compile failed")
        native_run = common._run_native_oracle(test, pro.logdir / "native-run", commands["native_run"],
                                               native_bin, work["native-home"])
        test.assertIsNone(native_run.ended)
        test.assertEqual((native_run.status, native_run.stdout, native_run.stderr), (0, expected, b""),
                         "fresh native cgrun006 output differs from protected upstream golden")
        record["native_compile"] = {"returncode": 0}
        record["native_run"] = {"returncode": 0, "stdout_sha256": _sha(native_run.stdout)}

        print("[lazy-list-cgrun006] compile through installed compiler at original -O0", flush=True)
        installed_build = basics._compile(test, pro, "installed-compile", commands["installed_compile"],
                                           work["installed"])
        demo.retain_build(pro.logdir, "installed", work["installed"] / SOURCE_NAME, jar)
        demo.retain_build(pro.logdir, "capture", capture / DOC_NAME, capture / RECEIPT_NAME)
        test.assertEqual(installed_build.returncode, 0,
                         "installed cgrun006 compile failed; preserve source-bound refusal evidence")
        test.assertEqual(installed_build.stdout, b"Compiling cgrun006.hs\nLinking cgrun006.jar\n")
        stderr_classification = _compile_stderr_classification(installed_build.stderr, pro.java)
        test.assertIsNotNone(stderr_classification, "compiler stderr must be empty or the exact Java alias notice")
        test.assertTrue(jar.is_file())
        captured = _check_installed_capture(test, capture, jar, source)
        record["installed_compile"] = {"returncode": 0, "stderr_classification": stderr_classification}
        record["source_capture"] = captured

        basics._place_only_jar(test, pro, jar, copied)
        common.shared._check_process_probe(test, copied.name, work["copy"], pro.env)
        for attempt in (1, 2):
            before_tmp = demo.snapshot_tree(pro.tmp)
            before_home = demo.snapshot_tree(pro.home)
            print(f"[lazy-list-cgrun006] copied-only JAR launch {attempt}", flush=True)
            run = basics._run_jar(test, pro, f"copied-jar-{attempt}", commands["copied_jar_run"], work["copy"])
            record["copied_jar_runs"].append({"returncode": run.returncode,
                "stdout_sha256": _sha(run.stdout), "stderr_sha256": _sha(run.stderr)})
            test.assertEqual((run.returncode, run.stdout, run.stderr), (0, expected, b""),
                             f"copied cgrun006 JAR launch {attempt} differs from upstream golden")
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
        (pro.logdir / "lazy-list-comparison.json").write_text(
            json.dumps(record, sort_keys=True, indent=2) + "\n", encoding="utf-8")
        basics._assert_file_bindings(test, bindings)


class LazyListSourceControls(unittest.TestCase):
    def test_upstream_source_golden_license_capture_and_cycle_are_bound(self) -> None:
        source = _source(self)
        self.assertEqual(GOLDEN.read_bytes(), b"13\n")
        self.assertEqual(_sha(GOLDEN.read_bytes()), GOLDEN_SHA256)
        self.assertEqual(_sha(LICENSE.read_bytes()), LICENSE_SHA256)
        evidence = json.loads(EVIDENCE.read_bytes())
        self.assertEqual((evidence.get("upstream_revision"), evidence.get("case"),
                          evidence.get("declaration"), evidence.get("action")),
                         ("2c2ebfa8a18a017f023d3681efc98e6731281abd", "cgrun006",
                          "test('cgrun006', normal, compile_and_run, [''])", "normal"))
        self.assertEqual(evidence.get("ways"), {"selected": ["normal"], "all_T_extra_way": "g1",
                                                 "expected_normal_passes": 1, "expected_g1_skips": 1})
        self.assertEqual(evidence.get("official_run", {}).get("runtime_started"), False)
        self.assertEqual(evidence.get("official_run", {}).get("status"), "COMPILE_FAILURE")
        shape = _check_source_document(self, _capture_doc(self), source)
        self.assertEqual((shape["private"]["ord"], shape["count_local"]["ord"],
                          shape["cycle_head"]["name"], shape["cycle_tail"]["name"]),
                         (0, 1, "ones", "ones1"))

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


class NativeLazyListPipeline(unittest.TestCase):
    def test_cgrun006_matches_fresh_native_and_two_copied_jar_runs(self) -> None:
        _run_pipeline(self)


if __name__ == "__main__":
    unittest.main()
