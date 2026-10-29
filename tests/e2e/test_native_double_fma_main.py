#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Pinned source/capture contract for the Double# FMA caller helper.

This is a pure fixture check. It does not claim native CLI or JVM acceptance.
"""
from __future__ import annotations

from fractions import Fraction
import hashlib
import importlib.util
import json
from pathlib import Path
import struct
import sys
import unittest
import zipfile

ROOT = Path(__file__).resolve().parents[2]
FIXTURE = ROOT / "tests/e2e/fixtures/native-double-fma-main"
SOURCE_SHA256 = "897552ef806645f5670b9dd80f391d0df9f74dc5c6997d5b5d9ad9c31a96aa59"
DOC_SHA256 = "6686524493702b4a23abb3bb3df7ea5b24677fc4f9f7c0d48b9dc37cd1888494"
ORACLE_ROW = 27
EXACT_ORACLE_SELECTOR = 96
ROW_BITS = (0x3FF0000000000001, 0x3FEFFFFFFFFFFFFE, 0xBFF0000000000000)
EXPECTED_BITS = 0xB970000000000000
EXPECTED_SIGNED = -5084563979301289984
DOUBLE_VARIANTS = {
    "fmadd": {
        "fixture": FIXTURE / "Main.hs",
        "capture_fixture": FIXTURE / "Main.jstg.json",
        "capture_provenance": FIXTURE / "capture.json",
        "capture_doc_sha256": DOC_SHA256,
        "primitive": "fmaddDouble#",
        "selector": 96,
        "model": "Fmadd",
        "source_sha256": SOURCE_SHA256,
        "capture_status": "CAPTURED",
    },
    "fmsub": {
        "fixture": ROOT / "tests/e2e/fixtures/native-double-fma-main-fmsub/Main.hs",
        "capture_fixture": ROOT / "tests/e2e/fixtures/native-double-fma-main-fmsub/Main.jstg.json",
        "capture_provenance": ROOT / "tests/e2e/fixtures/native-double-fma-main-fmsub/capture.json",
        "primitive": "fmsubDouble#",
        "selector": 120,
        "model": "Fmsub",
        "source_sha256": "a0ed982d3bf5cb232ad67a0c2ea32c0167c85fce3bbd07ffa413ffffe2aa2fee",
        "capture_doc_sha256": "5ddf3ac7d838656cd1c37a8230975e286dcf310aefac72882896b6205495f359",
        "capture_status": "CAPTURED",
    },
    "fnmadd": {
        "fixture": ROOT / "tests/e2e/fixtures/native-double-fma-main-fnmadd/Main.hs",
        "capture_fixture": ROOT / "tests/e2e/fixtures/native-double-fma-main-fnmadd/Main.jstg.json",
        "capture_provenance": ROOT / "tests/e2e/fixtures/native-double-fma-main-fnmadd/capture.json",
        "primitive": "fnmaddDouble#",
        "selector": 144,
        "model": "Fnmadd",
        "source_sha256": "51f482b8bf43974c1d73593eeae968352261d96ed0099e8c3aa319ca127b960e",
        "capture_doc_sha256": "5c66984d2b2641d6f056f6622a8163194976dc44d2d7544a259ec10592370bc8",
        "capture_status": "CAPTURED",
    },
    "fnmsub": {
        "fixture": ROOT / "tests/e2e/fixtures/native-double-fma-main-fnmsub/Main.hs",
        "capture_fixture": ROOT / "tests/e2e/fixtures/native-double-fma-main-fnmsub/Main.jstg.json",
        "capture_provenance": ROOT / "tests/e2e/fixtures/native-double-fma-main-fnmsub/capture.json",
        "primitive": "fnmsubDouble#",
        "selector": 168,
        "model": "Fnmsub",
        "source_sha256": "12643890eef9c59b59781f9cbf7d9247565b5fd8b23d0fb27cb03536345ae74b",
        "capture_doc_sha256": "99b4919f3f1ec89dd8ce0fe80b37e4d4d176bfd5d03f8124c1f5d0d21d348576",
        "capture_status": "CAPTURED",
    },
}
NATIVE_FMA_TEST = ROOT / "tests/e2e/test_native_fma.py"
CAPTURE_DOC = "Main.jstg.json"
CAPTURE_RECEIPT = "receipt.json"
LINK_PATH = "hs/main/Main.link.json"


def _load_native_fma():
    spec = importlib.util.spec_from_file_location("native_fma_for_double_main_fixture", NATIVE_FMA_TEST)
    if spec is None or spec.loader is None:
        raise AssertionError("cannot load the maintained native FMA source/oracle contract")
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _entries(doc: dict) -> list[dict]:
    return [entry for group in doc["bindings"] if group.get("kind") == "bind"
            for entry in group["binds"]]


def _entry(entries: list[dict], name: str) -> dict:
    matches = [entry for entry in entries
               if entry["binder"]["id"].get("unit") == "main"
               and entry["binder"]["id"].get("module") == "Main"
               and entry["binder"]["id"].get("ns") == "v"
               and entry["binder"]["id"].get("name") == name]
    if len(matches) != 1:
        raise AssertionError(f"expected one captured source binding {name!r}")
    return matches[0]


def _load(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    if spec is None or spec.loader is None:
        raise AssertionError(f"cannot load maintained helper {path}")
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


basics = _load("installed_cli_basics_for_double_fma_main", ROOT / "tests/e2e/test_native_installed_cli_basics.py")
native_fma = _load("native_fma_contract_for_double_fma_main", NATIVE_FMA_TEST)
native_compile_tools = _load("native_compiler_runner_for_double_fma_main",
                             ROOT / "tests/e2e/test_native_fp_negate_pipeline.py")
native_tools = _load("native_reference_tools_for_double_fma_main", ROOT / "tests/e2e/native_reference_tools.py")
common, demo = basics.common, basics.demo


def _check_captured_doc(test: unittest.TestCase, source: bytes, doc_bytes: bytes,
                        variant: str = "fmadd") -> dict:
    case = DOUBLE_VARIANTS[variant]
    test.assertEqual(_sha(source), case["source_sha256"])
    test.assertIsNotNone(case["capture_doc_sha256"], f"{variant} capture is not yet pinned")
    test.assertEqual(_sha(doc_bytes), case["capture_doc_sha256"])
    doc = json.loads(doc_bytes)
    test.assertEqual((doc.get("format"), doc.get("version"), doc.get("opt")),
                     ("jstg", "2.2-draft", "-O1"))
    test.assertEqual(doc.get("module"), {"unit": "main", "name": "Main"})
    entries = _entries(doc)
    worker = _entry(entries, "fused")
    worker_id = worker["binder"]["id"]
    rhs = worker["rhs"]
    test.assertEqual((rhs.get("kind"), rhs.get("update"), rhs.get("ccs"), rhs.get("free"),
                      rhs.get("type_reps")), ("closure", "reentrant", "dont-care", [], ["double"]))
    formals = rhs.get("args")
    test.assertIsInstance(formals, list)
    test.assertEqual([formal.get("reps") for formal in formals], [["double"], ["double"], ["double"]])
    test.assertEqual(rhs.get("body"), {"args": [{"var": formal["id"]} for formal in formals], "e": "op",
                                        "op": {"k": "primop", "name": case["primitive"]},
                                        "result_reps": ["double"]})
    result_rhs = _entry(entries, "resultString")["rhs"]
    expr = result_rhs["body"]
    call = expr["scrut"]
    test.assertEqual(call.get("fun"), worker_id)
    test.assertEqual(tuple(int(arg["lit"]["bits"], 16) for arg in call.get("args", [])), ROW_BITS)
    return {"worker_identity": worker_id, "result_identity": _entry(entries, "resultString")["binder"]["id"]}


def _check_installed_capture(test: unittest.TestCase, capture: Path, jar: Path, source: bytes,
                             variant: str = "fmadd") -> dict:
    case = DOUBLE_VARIANTS[variant]
    test.assertTrue(capture.is_dir() and not capture.is_symlink(), "missing installed source capture")
    test.assertEqual({path.name for path in capture.iterdir()}, {CAPTURE_DOC, CAPTURE_RECEIPT})
    doc_path, receipt_path = capture / CAPTURE_DOC, capture / CAPTURE_RECEIPT
    test.assertTrue(doc_path.is_file() and not doc_path.is_symlink())
    test.assertTrue(receipt_path.is_file() and not receipt_path.is_symlink())
    doc_bytes, receipt_bytes = doc_path.read_bytes(), receipt_path.read_bytes()
    test.assertLessEqual(len(doc_bytes), 1 << 20)
    shape = _check_captured_doc(test, source, doc_bytes, variant)
    receipt = json.loads(receipt_bytes)
    test.assertEqual(set(receipt), {"schema_version", "phase", "source_sha256", "jstg_sha256", "jar_sha256"})
    test.assertEqual((receipt.get("schema_version"), receipt.get("phase")), (1, "assembled"))
    test.assertEqual(receipt.get("source_sha256"), _sha(source))
    test.assertEqual(receipt.get("jstg_sha256"), _sha(doc_bytes))
    test.assertEqual(receipt.get("jar_sha256"), _sha(jar.read_bytes()))
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        test.assertEqual(names.count(LINK_PATH), 1)
        link = json.loads(archive.read(LINK_PATH))
        test.assertEqual((link.get("format"), link.get("version"), link.get("unit"), link.get("module")),
                         ("ghc-jvm-link", 2, "main", "Main"))
        rows = link.get("bindings")
        test.assertIsInstance(rows, list)
        worker_rows = [row for row in rows if row.get("id") == shape["worker_identity"]]
        test.assertEqual(len(worker_rows), 1)
        test.assertEqual((worker_rows[0].get("kind"), worker_rows[0].get("arity"),
                          worker_rows[0].get("arg_reps"), worker_rows[0].get("result_reps")),
                         ("function", 3, ["double"] * 3, ["double"]))
        owner = link.get("class")
        test.assertIsInstance(owner, str)
        class_path = owner + ".class"
        test.assertEqual(names.count(class_path), 1)
        class_bytes = archive.read(class_path)
        test.assertTrue(class_bytes.startswith(b"\xca\xfe\xba\xbe"))
        shape.update({"jar_sha256": _sha(jar.read_bytes()), "link_sha256": _sha(archive.read(LINK_PATH)),
                      "main_class_sha256": _sha(class_bytes)})
    return shape


class NativeDoubleFmaMainFixture(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.source_bytes = (FIXTURE / "Main.hs").read_bytes()
        cls.doc_bytes = (FIXTURE / "Main.jstg.json").read_bytes()
        cls.capture = json.loads((FIXTURE / "capture.json").read_bytes())
        cls.doc = json.loads(cls.doc_bytes)
        cls.entries = _entries(cls.doc)
        cls.native_fma = _load_native_fma()

    def test_capture_is_bound_to_source_and_pinned_frontend(self) -> None:
        self.assertEqual(_sha(self.source_bytes), SOURCE_SHA256)
        self.assertEqual(_sha(self.doc_bytes), DOC_SHA256)
        self.assertEqual(self.capture["source_sha256"], SOURCE_SHA256)
        self.assertEqual(self.capture["document_sha256"], DOC_SHA256)
        self.assertEqual(self.capture["document_bytes"], len(self.doc_bytes))
        self.assertEqual(self.capture["frontend_sha256"],
                         "2cde7f1433a471f243ed179573a1c61fd635cdec5409ae047a80a7d17b70e2e5")
        self.assertEqual(self.capture["frontend_profile_sha256"],
                         "cb25088d1bb6437db086ec7e1d270bac651225159dedc1c9c7854559476e3ac4")
        self.assertEqual(self.capture["flags"],
                         ["-O1", "-no-link", "-no-user-package-db", "-package-env", "-"])
        self.assertEqual(self.doc["module"], {"unit": "main", "name": "Main"})
        self.assertEqual(self.doc["opt"], "-O1")
        self.assertEqual(self.capture["primitive"], "fmaddDouble#")
        self.assertEqual(self.capture["oracle_selector"], EXACT_ORACLE_SELECTOR)

    def test_captured_double_worker_and_fused_witness_match_oracle_row(self) -> None:
        worker = _entry(self.entries, "fused")
        worker_id = worker["binder"]["id"]
        self.assertEqual((worker_id["entity"], worker_id["ord"]), ("binding", 0))
        self.assertIs(worker["binder"]["exported"], True)
        rhs = worker["rhs"]
        self.assertEqual((rhs["kind"], rhs["update"], rhs["ccs"], rhs["free"], rhs["type_reps"]),
                         ("closure", "reentrant", "dont-care", [], ["double"]))
        self.assertEqual([arg["reps"] for arg in rhs["args"]], [["double"], ["double"], ["double"]])
        formals = [arg["id"] for arg in rhs["args"]]
        self.assertEqual(len({json.dumps(arg, sort_keys=True) for arg in formals}), 3)
        self.assertEqual(rhs["body"], {
            "args": [{"var": ident} for ident in formals],
            "e": "op",
            "op": {"k": "primop", "name": "fmaddDouble#"},
            "result_reps": ["double"],
        })

        result = _entry(self.entries, "resultString")["rhs"]
        self.assertEqual((result["kind"], result["update"], result["ccs"], result["free"], result["type_reps"]),
                         ("closure", "updatable", "caf", [], ["lifted"]))
        expr = result["body"]
        scrutinee = expr["scrut"]
        self.assertEqual((expr["e"], expr["alt_type"]), ("case", {"rep": "double", "t": "prim"}))
        self.assertEqual(scrutinee["e"], "app")
        self.assertEqual(scrutinee["fun"], worker_id)
        bits = tuple(int(arg["lit"]["bits"], 16) for arg in scrutinee["args"])
        self.assertEqual(bits, ROW_BITS)
        chain = []
        while expr.get("e") == "case":
            op = expr["scrut"].get("op", {}).get("name")
            if op is not None:
                chain.append(op)
            self.assertEqual(len(expr["alts"]), 1)
            expr = expr["alts"][0]["rhs"]
        self.assertEqual(chain, ["castDoubleToWord64#", "word64ToWord#", "word2Int#"])
        self.assertEqual(expr["e"], "app")
        self.assertEqual(expr["fun"]["name"], "itos")

        # This is DOUBLE_ROWS[1] / native FloatingFmaSlice output row 27.
        oracle_row = next(row for row in self.native_fma.DOUBLE_ROWS if row[0] == ORACLE_ROW)
        self.assertEqual(tuple(oracle_row[1:]), bits)
        # Fraction computes the exact product plus z; float() performs the
        # IEEE binary64 rounding used as an independent one-rounding witness.
        x, y, z = [struct.unpack(">d", struct.pack(">Q", value))[0] for value in bits]
        exact = Fraction.from_float(x) * Fraction.from_float(y) + Fraction.from_float(z)
        fused = float(exact)
        fused_bits = struct.unpack(">Q", struct.pack(">d", fused))[0]
        separately_rounded = x * y + z
        separate_bits = struct.unpack(">Q", struct.pack(">d", separately_rounded))[0]
        self.assertEqual(fused_bits, EXPECTED_BITS)
        self.assertEqual(self.native_fma.model.fma_lane("Fmadd", "D", *oracle_row[1:]), fused_bits)
        self.assertEqual(separate_bits, 0, "row 27 must distinguish fused from separate operations")
        signed = fused_bits if fused_bits < (1 << 63) else fused_bits - (1 << 64)
        self.assertEqual(signed, EXPECTED_SIGNED)

    def test_parameterized_double_variants_bind_frozen_exact_rows(self) -> None:
        exact_rows = self.native_fma._exact385_inputs(self)
        oracle_row = next(row for row in self.native_fma.DOUBLE_ROWS if row[0] == ORACLE_ROW)
        self.assertEqual(tuple(oracle_row[1:]), ROW_BITS)
        base_source = (FIXTURE / "Main.hs").read_bytes()
        for name, case in DOUBLE_VARIANTS.items():
            with self.subTest(variant=name):
                source = case["fixture"].read_bytes()
                self.assertEqual(_sha(source), case["source_sha256"])
                self.assertEqual(
                    source,
                    base_source.replace(b"fmaddDouble#", case["primitive"].encode("ascii")),
                    "variant fixture must preserve the fmadd Main except for its named primop",
                )
                expected_bits = self.native_fma.model.fma_lane(case["model"], "D", *ROW_BITS)
                self.assertIsNotNone(expected_bits)
                expected_signed = expected_bits if expected_bits < (1 << 63) else expected_bits - (1 << 64)
                selector = case["selector"]
                self.assertEqual(exact_rows[selector], expected_signed)
                self.assertEqual(selector, EXACT_ORACLE_SELECTOR + 24 * (tuple(DOUBLE_VARIANTS).index(name)))
                self.assertEqual(case["capture_status"], "CAPTURED")
                capture = case["capture_fixture"].read_bytes()
                shape = _check_captured_doc(self, source, capture, name)
                self.assertEqual(shape["worker_identity"]["ord"], 0)
                provenance = json.loads(case["capture_provenance"].read_bytes())
                self.assertEqual(provenance["document_sha256"], _sha(capture))
                self.assertEqual(provenance["document_bytes"], len(capture))
                self.assertEqual(provenance["source_sha256"], _sha(source))
                self.assertEqual(provenance["primitive"], case["primitive"])
                self.assertEqual(provenance["oracle_selector"], selector)
                self.assertEqual(provenance["capture_controller_exit"], 0)
                self.assertEqual(provenance["frontend_sha256"],
                                 "2cde7f1433a471f243ed179573a1c61fd635cdec5409ae047a80a7d17b70e2e5")
                self.assertEqual(provenance["frontend_profile_sha256"],
                                 "cb25088d1bb6437db086ec7e1d270bac651225159dedc1c9c7854559476e3ac4")
                self.assertEqual(provenance["flags"], ["-O1", "-no-link", "-no-user-package-db", "-package-env", "-"])
                self.assertEqual(provenance["capture_status"], "SOURCE_CAPTURE_ONLY")
                if name == "fmadd":
                    self.assertEqual((selector, expected_signed), (EXACT_ORACLE_SELECTOR, EXPECTED_SIGNED))


def _run_full_pipeline(test: unittest.TestCase, variant: str = "fmadd") -> None:
    case = DOUBLE_VARIANTS[variant]
    if case["capture_doc_sha256"] is None:
        test.skipTest(f"{variant} frontend capture is UNRUN; installed pipeline awaits the shared capture batch")
    source = case["fixture"].read_bytes()
    test.assertEqual(_sha(source), case["source_sha256"])
    oracle_rows = native_fma._exact385_inputs(test)
    oracle_source = native_fma.EXACT_ORACLE_SOURCE.read_bytes()
    oracle_main_path = ROOT / "tests/primops/fixtures/fma-exact-oracle/FmaExactOracleNativeMain.hs"
    oracle_main = oracle_main_path.read_bytes()
    test.assertEqual(_sha(oracle_main), "d55282fcd664978e6dfdd982aea191ef2c29fe59915337f6d0fcbc5b688491fd")
    oracle_expected = native_fma.EXACT_ORACLE_EXPECTED.read_bytes()
    test.assertEqual(_sha(oracle_expected), native_fma.EXACT_ORACLE_EXPECTED_SHA256)
    oracle_selector = case["selector"]
    expected_bits = native_fma.model.fma_lane(case["model"], "D", *ROW_BITS)
    if variant == "fmadd":
        test.assertEqual(expected_bits, EXPECTED_BITS)
    expected_signed = expected_bits if expected_bits < (1 << 63) else expected_bits - (1 << 64)
    test.assertEqual(oracle_rows[oracle_selector], expected_signed)
    expected_stdout = f"{expected_signed}\n".encode("ascii")
    tag = "native-double-fma-main" if variant == "fmadd" else "native-double-fma-main-" + variant
    pro = basics._prologue(test, tag)
    work_names = ("oracle", "native-main", "native-tmp", "native-home", "installed", "copy")
    work = {name: demo.fresh_work(test, f"{tag}-{name}-") for name in work_names}
    native_env = basics._sealed_env(test, work["native-tmp"], work["native-home"])
    native_profile = pro.logdir / "native-reference-tools.sb"
    native_tools.build_profile(pro.profile, native_profile, ghc=basics.PINNED_GHC,
                               expected_ghc_sha256=basics.PINNED_GHC_SHA256)
    (work["oracle"] / "FmaExactOracle.hs").write_bytes(oracle_source)
    (work["oracle"] / "FmaExactOracleNativeMain.hs").write_bytes(oracle_main)
    (work["oracle"] / "native-exact385.expected").write_bytes(oracle_expected)
    (work["native-main"] / "Main.hs").write_bytes(source)
    installed_source = work["installed"] / "Main.hs"
    installed_source.write_bytes(source)
    oracle_bin = work["oracle"] / "fma-exact-oracle"
    native_bin = work["native-main"] / "native-double-fma-main"
    jar = work["installed"] / "Main.jar"
    capture = work["installed"] / "capture"
    copied = work["copy"] / "Main.jar"
    test.assertFalse(capture.exists() or capture.is_symlink())
    commands = {
        "oracle_compile": [str(basics.PINNED_GHC), "+RTS", "-M384m", "-RTS", "-O1", "-mfma", "-rtsopts",
                           "FmaExactOracleNativeMain.hs", "-o", str(oracle_bin)],
        "oracle_run": [str(oracle_bin), "+RTS", "-M384m", "-RTS"],
        "native_main_compile": [str(basics.PINNED_GHC), "+RTS", "-M384m", "-RTS", "-O1", "-mfma", "-rtsopts",
                                "Main.hs", "-o", str(native_bin)],
        "native_main_run": [str(native_bin), "+RTS", "-M384m", "-RTS"],
        "installed_compile": [str(pro.cli), "+RTS", "-M384m", "-RTS", "-O1", "--save-main-jstg",
                              str(capture), "Main.hs"],
        "copied_jar_run": [str(pro.java), "-Xmx1g", "-XX:ActiveProcessorCount=4", "-jar", str(copied)],
    }
    files = basics._stable_files(pro) | {
        "test": Path(__file__), "main_fixture": case["fixture"],
        "main_jstg_fixture": case["capture_fixture"], "capture_provenance": case["capture_provenance"],
        "native_fma_contract": NATIVE_FMA_TEST,
        "native_reference_source": native_fma.ORACLE_PATH,
        "native_reference_main": native_fma.ORACLE_MAIN_PATH,
        "native_case_contract": native_fma.CASE_PATH,
        "native_reference_tools": Path(native_tools.__file__),
        "native_compiler_runner": Path(native_compile_tools.__file__),
        "native_reference_profile": native_profile,
        "pinned_native_ghc": basics.PINNED_GHC,
        "native_exact_source": native_fma.EXACT_ORACLE_SOURCE,
        "native_exact_main": oracle_main_path,
        "native_exact_expected": native_fma.EXACT_ORACLE_EXPECTED,
        "oracle_source_copy": work["oracle"] / "FmaExactOracle.hs",
        "oracle_main_copy": work["oracle"] / "FmaExactOracleNativeMain.hs",
        "oracle_expected_copy": work["oracle"] / "native-exact385.expected",
        "native_main_source": work["native-main"] / "Main.hs",
        "installed_source": installed_source,
        "sandbox_helper": Path(common.jvm_sandbox.__file__),
        "sandbox_exec": Path(common.jvm_sandbox.SANDBOX_EXEC),
        "procgroup_helper": ROOT / "scripts/procgroup.py",
        "env_helper": ROOT / "scripts/agent_env.py",
        "cpu_shell": Path("/bin/sh"),
    }
    bindings = basics._record_inputs(test, pro.logdir, files=files, commands=commands)
    record = {"native_oracle": "UNRUN", "native_main": "UNRUN", "installed_compile": "UNRUN",
              "copied_jar_runs": [], "oracle_selector": oracle_selector,
              "expected_stdout": expected_stdout.decode("ascii"),
              "claim": f"one source-bound Double# {variant} CAF Main, compared with frozen native-exact385 selector {oracle_selector}"}
    try:
        built_oracle = native_compile_tools._run_compiler(test, pro.logdir, "oracle-compile",
            commands["oracle_compile"], work["oracle"], common.COMPILE_TIMEOUT, native_env, native_profile)
        demo.retain_build(pro.logdir, "oracle", work["oracle"] / "FmaExactOracle.hs", oracle_bin)
        test.assertEqual(built_oracle.returncode, 0, "pinned FmaExactOracle failed to compile")
        oracle_run = common._run_native_oracle(test, pro.logdir / "oracle-run", commands["oracle_run"],
                                               oracle_bin, work["native-home"])
        test.assertIsNone(oracle_run.ended)
        test.assertEqual((oracle_run.status, oracle_run.stderr), (0, b""), "fresh native exact oracle failed")
        test.assertEqual(oracle_run.stdout, oracle_expected,
                         "fresh native-exact385 output differs from its frozen bytes")
        selected_line = f"{oracle_selector} {expected_signed}\n".encode("ascii")
        test.assertEqual(oracle_run.stdout.splitlines()[oracle_selector], selected_line.rstrip(b"\n"))
        record["native_oracle"] = {"returncode": 0, "stdout_sha256": _sha(oracle_run.stdout), "rows": 385}

        built_native = native_compile_tools._run_compiler(test, pro.logdir, "native-main-compile",
            commands["native_main_compile"], work["native-main"], common.COMPILE_TIMEOUT, native_env, native_profile)
        demo.retain_build(pro.logdir, "native-main", work["native-main"] / "Main.hs", native_bin)
        test.assertEqual(built_native.returncode, 0, "fresh native Double FMA Main failed to compile")
        native_run = common._run_native_oracle(test, pro.logdir / "native-main-run", commands["native_main_run"],
                                              native_bin, work["native-home"])
        test.assertIsNone(native_run.ended)
        test.assertEqual((native_run.status, native_run.stderr, native_run.stdout),
                         (0, b"", expected_stdout),
                         f"fresh native Main differs from frozen native-exact385 selector {oracle_selector}")
        record["native_main"] = {"returncode": 0, "stdout_sha256": _sha(native_run.stdout)}

        built_cli = basics._compile(test, pro, "installed-compile", commands["installed_compile"], work["installed"])
        demo.retain_build(pro.logdir, "installed", installed_source, jar)
        demo.retain_build(pro.logdir, "capture", capture / CAPTURE_DOC, capture / CAPTURE_RECEIPT)
        test.assertEqual(built_cli.returncode, 0, "installed Double FMA Main compile failed; preserve refusal evidence")
        test.assertEqual(built_cli.stdout, b"Compiling Main.hs\nLinking Main.jar\n")
        if built_cli.stderr == b"":
            stderr_kind = "empty"
        else:
            canonical_java = Path(pro.java).resolve(strict=True)
            expected_notice = f"Java alias resolves to {canonical_java}\n".encode("utf-8")
            test.assertEqual(built_cli.stderr, expected_notice,
                             "installed compile stderr changed beyond the existing Java alias notice")
            stderr_kind = "java-alias-notice"
        shape = _check_installed_capture(test, capture, jar, source, variant)
        capture_bindings = {name: basics._file_binding(capture / name)
                            for name in (CAPTURE_DOC, CAPTURE_RECEIPT)}
        record["installed_compile"] = {"returncode": 0, "stderr_classification": stderr_kind,
                                       "capture": shape}

        basics._place_only_jar(test, pro, jar, copied)
        common.shared._check_process_probe(test, copied.name, work["copy"], pro.env)
        outputs = []
        for attempt in (1, 2):
            before_tmp, before_home = demo.snapshot_tree(pro.tmp), demo.snapshot_tree(pro.home)
            run = basics._run_jar(test, pro, f"copied-jar-{attempt}", commands["copied_jar_run"], work["copy"])
            record["copied_jar_runs"].append({"returncode": run.returncode,
                                               "stdout_sha256": _sha(run.stdout),
                                               "stderr_sha256": _sha(run.stderr)})
            test.assertEqual((run.returncode, run.stdout, run.stderr),
                             (0, expected_stdout, b""),
                             f"copied JAR launch {attempt} differs from selector {oracle_selector}")
            ok, pids = demo.pgrep_marker(copied.name)
            test.assertTrue(ok, "owned JVM process probe failed")
            test.assertEqual(pids, [], "copied JAR process remains live after completion")
            test.assertEqual(demo.without_jvm_admin(demo.snapshot_tree(pro.tmp) - before_tmp), [])
            test.assertEqual(demo.snapshot_tree(pro.home) - before_home, set())
            test.assertEqual(list(work["copy"].iterdir()), [copied])
            test.assertEqual(_sha(copied.read_bytes()), _sha(jar.read_bytes()))
            outputs.append(run.stdout)
        test.assertEqual(outputs, [expected_stdout, expected_stdout])
        basics._assert_file_bindings(test, capture_bindings)
        record["acceptance"] = "PASS"
    finally:
        (pro.logdir / "double-fma-main-comparison.json").write_text(
            json.dumps(record, sort_keys=True, indent=2) + "\n", encoding="utf-8")
        basics._assert_file_bindings(test, bindings)


class NativeDoubleFmaMainPipeline(unittest.TestCase):
    def test_installed_native_double_fma_main(self) -> None:
        _run_full_pipeline(self)

    def test_installed_native_double_fma_variants(self) -> None:
        for variant in ("fmsub", "fnmadd", "fnmsub"):
            with self.subTest(variant=variant):
                _run_full_pipeline(self, variant)


if __name__ == "__main__":
    unittest.main()
