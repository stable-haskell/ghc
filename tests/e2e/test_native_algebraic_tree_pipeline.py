#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Fresh native GHC and copied-JAR acceptance for pinned cgrun007.

Pure controls:
  python3 -B tests/e2e/test_native_algebraic_tree_pipeline.py AlgebraicTreeSourceControls -v

The full pipeline is a bounded single-source acceptance, not a broader
Haskell claim. It needs the admitted heavy lease plus caller-bound profiles.
"""
from __future__ import annotations

import importlib.util
import json
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


def _load(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


basics = _load("installed_cli_basics_for_algebraic_tree",
               ROOT / "tests/e2e/test_native_installed_cli_basics.py")
native_reference = _load("reference_tools_for_algebraic_tree",
                          ROOT / "tests/e2e/native_reference_tools.py")
native_compile = _load("compiler_runner_for_algebraic_tree",
                       ROOT / "tests/e2e/test_native_fp_negate_pipeline.py")
common, demo = basics.common, basics.demo

FIXTURE_DIR = ROOT / "tests/e2e/fixtures/upstream-cgrun007"
SOURCE = FIXTURE_DIR / "cgrun007.hs"
GOLDEN = FIXTURE_DIR / "cgrun007.stdout"
CAPTURE_DOC = FIXTURE_DIR / "Main.jstg.json"
CAPTURE_PROVENANCE = FIXTURE_DIR / "capture.json"
EVIDENCE = FIXTURE_DIR / "evidence.json"
LICENSE = FIXTURE_DIR / "LICENSE"
SOURCE_SHA256 = "99229ba801a294e7d60b05f07480219f4f7859e57f9ff7bbfd89a2f8a492aeb6"
GOLDEN_SHA256 = "f0b5c2c2211c8d67ed15e75e656c7862d086e9245420892a7de62cd9ec582a06"
DOC_SHA256 = "6fdc9b819d573cbbddadf614a1ea2a857d746c3db3a91163dd570412c6986c5e"
CAPTURE_SHA256 = "8adfd1e438c7de0ba7cd567fe73907fe9558df53602b0c0250c5c0f7b131e0e7"
LICENSE_SHA256 = "e06c13b8a117652621781c15d622bd4c62c568307954f7136955b4b656d14ec1"
SOURCE_NAME = "cgrun007.hs"
DOC_NAME = "Main.jstg.json"
RECEIPT_NAME = "receipt.json"
LINK_NAME = "hs/main/Main.link.json"
COMPILE_TIMEOUT = 300


def _sha(data: bytes) -> str:
    return common._sha(data)


def _source(test: unittest.TestCase) -> bytes:
    raw = SOURCE.read_bytes()
    test.assertEqual(_sha(raw), SOURCE_SHA256,
                     "pinned upstream cgrun007 source changed")
    return raw


def _capture_doc(test: unittest.TestCase) -> bytes:
    raw = CAPTURE_DOC.read_bytes()
    test.assertEqual(_sha(raw), DOC_SHA256,
                     "retained cgrun007 O0 capture changed")
    test.assertEqual(_sha(CAPTURE_PROVENANCE.read_bytes()), CAPTURE_SHA256,
                     "cgrun007 capture provenance changed")
    provenance_raw = CAPTURE_PROVENANCE.read_bytes()
    provenance = json.loads(provenance_raw)
    test.assertEqual(provenance.get("source_sha256"), SOURCE_SHA256)
    test.assertEqual(provenance.get("jstg_sha256"), DOC_SHA256)
    test.assertEqual(provenance.get("source_filename"), SOURCE_NAME)
    test.assertEqual(provenance.get("frontend_returncode"), 0)
    return raw


def _check_source_document(test: unittest.TestCase, raw: bytes,
                           source: bytes) -> dict:
    doc = common.canonical.parse(raw)
    test.assertEqual((doc.get("format"), doc.get("version"), doc.get("opt")),
                     ("jstg", "2.2-draft", "-O0"))
    test.assertEqual(doc.get("module"), {"unit": "main", "name": "Main"})
    groups = doc.get("bindings", [])
    by_name: dict[tuple, dict] = {}
    for group in groups:
        if not isinstance(group, dict) or group.get("kind") != "bind":
            continue
        for binding in group.get("binds", []):
            ident = binding.get("binder", {}).get("id", {})
            by_name[(ident.get("module"), ident.get("name"),
                     ident.get("ord"))] = (group, binding)
    # Tree constructors: Leaf (1-field) and Branch (2-field) workers exist.
    for name in ("Leaf", "Branch"):
        matches = [key for key in by_name
                   if key[0] == "Main" and key[1] == name]
        test.assertTrue(matches, f"constructor worker {name} missing")
    # Recursive height: one-arg reentrant closure casing on Tree.
    height = [pair for key, pair in by_name.items()
              if key[0] == "Main" and key[1] == "height"]
    test.assertEqual(len(height), 1, "height binding must be unique")
    group, binding = height[0]
    test.assertTrue(group.get("rec"), "height must be recursive")
    rhs = binding.get("rhs", {})
    test.assertEqual(rhs.get("update"), "reentrant")
    # Closed tree CAF: main_sat is updatable/caf with nested singleton lets.
    owner = [pair for key, pair in by_name.items()
             if key[0] == "Main" and key[1] == "main_sat"]
    test.assertEqual(len(owner), 1, "main_sat owner must be unique")
    _, owner_binding = owner[0]
    owner_rhs = owner_binding.get("rhs", {})
    test.assertEqual((owner_rhs.get("kind"), owner_rhs.get("update"),
                      owner_rhs.get("ccs")), ("closure", "updatable", "caf"))
    # Compiler-recorded IO entry: :Main.main applies runMainIO to Main.main.
    entry = by_name.get((":Main", "main", None))
    test.assertIsNotNone(entry, ":Main.main entry missing")
    entry_rhs = entry[1].get("rhs", {})
    entry_body = entry_rhs.get("body", {})
    test.assertEqual(entry_body.get("e"), "app")
    test.assertEqual(entry_body.get("fun", {}).get("name"), "runMainIO")
    test.assertEqual(entry_body.get("fun", {}).get("module"),
                     "GHC.Internal.TopHandler")
    # krep rows stay present but unresolved here (deferred resolution UNRUN).
    krep = [key for key in by_name if key[1] and "krep" in str(key[1])]
    test.assertTrue(krep, "krep rows must stay visible, never silently dropped")
    test.assertEqual(_sha(source), SOURCE_SHA256)
    return {"owner": ("main", "Main", "main_sat", 0)}


def _check_installed_capture(test: unittest.TestCase, capture: Path,
                             jar: Path, source: bytes) -> dict:
    test.assertTrue(capture.is_dir() and not capture.is_symlink())
    test.assertEqual({path.name for path in capture.iterdir()},
                     {DOC_NAME, RECEIPT_NAME})
    doc_path, receipt_path = capture / DOC_NAME, capture / RECEIPT_NAME
    test.assertTrue(doc_path.is_file() and not doc_path.is_symlink())
    test.assertTrue(receipt_path.is_file() and not receipt_path.is_symlink())
    doc_bytes = doc_path.read_bytes()
    test.assertLessEqual(len(doc_bytes), 1 << 20)
    test.assertEqual(_sha(doc_bytes), DOC_SHA256,
                     "installed compiler JSTG differs from pinned O0 capture")
    receipt = json.loads(receipt_path.read_bytes())
    test.assertEqual(set(receipt),
                     {"schema_version", "phase", "source_sha256",
                      "jstg_sha256", "jar_sha256"})
    test.assertEqual((receipt.get("schema_version"), receipt.get("phase")),
                     (1, "assembled"))
    test.assertEqual(receipt.get("source_sha256"), _sha(source))
    test.assertEqual(receipt.get("jstg_sha256"), _sha(doc_bytes))
    test.assertEqual(receipt.get("jar_sha256"), _sha(jar.read_bytes()))
    _check_source_document(test, doc_bytes, source)
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        test.assertIn(LINK_NAME, names)
        link = json.loads(archive.read(LINK_NAME))
        test.assertEqual((link.get("format"), link.get("version"),
                          link.get("unit"), link.get("module")),
                         ("ghc-jvm-link", 3, "main", "Main"))
        rows = link.get("bindings")
        test.assertIsInstance(rows, list)
        test.assertTrue(rows, "link must carry module bindings")
        labelled = [row for row in rows if "label" in row]
        test.assertTrue(labelled, "link must expose labelled entry methods")
        for row in labelled:
            test.assertRegex(str(row.get("label")), r"^(0|[1-9][0-9]*)$")
            test.assertIn("unit", row.get("id", {}),
                          "labelled method must be a global binding")
        identities = {(row.get("id", {}).get("module"),
                       row.get("id", {}).get("name")) for row in labelled}
        test.assertIn(("Main", "main"), identities)
        test.assertIn((":Main", "main"), identities)
        # Constructor callable identity: the labelled binding table carries
        # proper constructor Info rows — Leaf/Branch as global labelled
        # function methods with exact arity and representation shape.
        callables = {(row.get("id", {}).get("module"),
                      row.get("id", {}).get("name")): row for row in labelled}
        for name, arity, arg_reps in (("Leaf", 1, ["lifted"]),
                                      ("Branch", 2, ["lifted", "lifted"])):
            row = callables.get(("Main", name))
            test.assertIsNotNone(
                row, f"constructor worker Main.{name} missing from labelled bindings")
            test.assertEqual(
                (row.get("kind"), row.get("arity"),
                 row.get("arg_reps"), row.get("result_reps")),
                ("function", arity, arg_reps, ["lifted"]),
                f"Main.{name} labelled row must carry exact callable identity")
        # No bare local (unit-less) main_sat thunk may own a global row.
        bare = [row for row in rows
                if row.get("id", {}).get("name") == "main_sat"
                and "unit" not in row.get("id", {})]
        test.assertEqual(bare, [],
                         "private main_sat thunk leaked into global rows")
        # Static lifetime: the frontend records static info tables under
        # TyCon vocabulary ($tc names), never bare constructor worker
        # names; constructor static identity lives in the link
        # constructors table (Main Leaf tag 1, Main Branch tag 2).
        statics = link.get("statics", [])
        test.assertTrue(statics, "link must record static identities")
        static_names = {row.get("id", {}).get("name") for row in statics
                        if isinstance(row, dict)}
        test.assertIn("$tc'Leaf", static_names)
        test.assertIn("$tc'Branch", static_names)
        ctors = link.get("constructors")
        test.assertIsInstance(ctors, list)
        ctor_rows = {(row.get("id", {}).get("module"),
                     row.get("id", {}).get("name"), row.get("tag"))
                    for row in ctors if isinstance(row, dict)}
        test.assertIn(("Main", "Leaf", 1), ctor_rows)
        test.assertIn(("Main", "Branch", 2), ctor_rows)
        # Explicit-stack carrier: the standalone JAR bundles the RTS Fiber.
        fiber = [name for name in names
                 if name.endswith("ghcjvm/rts/Fiber.class")]
        test.assertTrue(fiber,
                        "standalone JAR must bundle the explicit-stack RTS")
        # Loader/Linker gate: the assembled classes validate before publish
        # (compiler-assemble-loader-check runs before install in QUALIFY.py);
        # here the link + bundled RTS plus entry wiring is the artifact.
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
    test.assertEqual(expected, b"5\n")
    test.assertEqual(_sha(expected), GOLDEN_SHA256)
    source_shape = _check_source_document(test, _capture_doc(test), source)
    pro = basics._prologue(test, "algebraic-tree-cgrun007")
    work_names = ("native", "native-tmp", "native-home", "installed", "copy")
    work = {name: demo.fresh_work(test, f"algebraic-tree-cgrun007-{name}-")
            for name in work_names}
    for path in (work["native"], work["installed"]):
        (path / SOURCE_NAME).write_bytes(source)
    native_env = basics._sealed_env(test, work["native-tmp"],
                                    work["native-home"])
    native_profile = pro.logdir / "native-reference-tools.sb"
    native_reference.build_profile(pro.profile, native_profile,
                                   ghc=basics.PINNED_GHC,
                                   expected_ghc_sha256=basics.PINNED_GHC_SHA256)
    native_bin = work["native"] / "native-cgrun007"
    jar = work["installed"] / "cgrun007.jar"
    copied = work["copy"] / jar.name
    capture = work["installed"] / "capture"
    test.assertFalse(capture.exists() or capture.is_symlink())
    commands = {
        "native_compile": [str(basics.PINNED_GHC), "+RTS", "-M384m", "-RTS",
                           "-O0", "-rtsopts", SOURCE_NAME, "-o",
                           str(native_bin)],
        "native_run": [str(native_bin), "+RTS", "-M384m", "-RTS"],
        "installed_compile": [str(pro.cli), "+RTS", "-M384m", "-RTS", "-O0",
                              "--save-main-jstg", str(capture), SOURCE_NAME],
        "copied_jar_run": [str(pro.java), "-Xmx1g",
                           "-XX:ActiveProcessorCount=4", "-jar", str(copied)],
    }
    files = basics._stable_files(pro) | {
        "test": Path(__file__), "source": SOURCE, "upstream_stdout": GOLDEN,
        "upstream_license": LICENSE, "pinned_jstg": CAPTURE_DOC,
        "capture_provenance": CAPTURE_PROVENANCE, "case_evidence": EVIDENCE,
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
    bindings = basics._record_inputs(test, pro.logdir, files=files,
                                     commands=commands)
    record = {"native_compile": "UNRUN", "native_run": "UNRUN",
              "installed_compile": "UNRUN", "copied_jar_runs": [],
              "source_capture": "UNSATISFIED",
              "expected_stdout": expected.decode("ascii"),
              "source_shape": source_shape,
              "claim": "one pinned cgrun007 O0 source only; "
                       "no broader compatibility claim"}
    try:
        print("[algebraic-tree-cgrun007] compile fresh pinned native GHC",
              flush=True)
        native_build = native_compile._run_compiler(
            test, pro.logdir, "native-compile",
            commands["native_compile"], work["native"], COMPILE_TIMEOUT,
            native_env, native_profile)
        demo.retain_build(pro.logdir, "native",
                          work["native"] / SOURCE_NAME, native_bin)
        test.assertEqual(native_build.returncode, 0,
                         "fresh pinned native cgrun007 compile failed")
        native_run = common._run_native_oracle(
            test, pro.logdir / "native-run", commands["native_run"],
            native_bin, work["native-home"])
        test.assertIsNone(native_run.ended)
        test.assertEqual((native_run.status, native_run.stdout,
                          native_run.stderr), (0, expected, b""),
                         "fresh native cgrun007 output differs from golden")
        record["native_compile"] = {"returncode": 0}
        record["native_run"] = {"returncode": 0,
                                "stdout_sha256": _sha(native_run.stdout)}

        print("[algebraic-tree-cgrun007] compile through installed "
              "candidate at original -O0", flush=True)
        installed_build = basics._compile(test, pro, "installed-compile",
                                          commands["installed_compile"],
                                          work["installed"])
        demo.retain_build(pro.logdir, "installed",
                          work["installed"] / SOURCE_NAME, jar)
        demo.retain_build(pro.logdir, "capture", capture / DOC_NAME,
                          capture / RECEIPT_NAME)
        test.assertEqual(installed_build.returncode, 0,
                         "installed cgrun007 compile failed; preserve "
                         "source-bound refusal evidence")
        test.assertEqual(installed_build.stdout,
                         b"Compiling cgrun007.hs\nLinking cgrun007.jar\n")
        stderr_classification = _compile_stderr_classification(
            installed_build.stderr, pro.java)
        test.assertIsNotNone(stderr_classification,
                              "compiler stderr must be empty or the exact "
                              "Java alias notice")
        test.assertTrue(jar.is_file())
        captured = _check_installed_capture(test, capture, jar, source)
        record["installed_compile"] = {
            "returncode": 0, "stderr_classification": stderr_classification}
        record["source_capture"] = captured

        basics._place_only_jar(test, pro, jar, copied)
        common.shared._check_process_probe(test, copied.name, work["copy"],
                                           pro.env)
        for attempt in (1, 2):
            before_tmp = demo.snapshot_tree(pro.tmp)
            before_home = demo.snapshot_tree(pro.home)
            print(f"[algebraic-tree-cgrun007] copied-only JAR launch "
                  f"{attempt}", flush=True)
            run = basics._run_jar(test, pro, f"copied-jar-{attempt}",
                                  commands["copied_jar_run"], work["copy"])
            record["copied_jar_runs"].append(
                {"returncode": run.returncode,
                 "stdout_sha256": _sha(run.stdout),
                 "stderr_sha256": _sha(run.stderr)})
            test.assertEqual((run.returncode, run.stdout, run.stderr),
                             (0, expected, b""),
                             "copied cgrun007 JAR launch differs from golden")
            marker_ok, pids = demo.pgrep_marker(copied.name)
            test.assertTrue(marker_ok)
            test.assertEqual(pids, [], "owned copied-JAR JVM remains live")
            test.assertEqual(demo.without_jvm_admin(
                demo.snapshot_tree(pro.tmp) - before_tmp), [])
            test.assertEqual(demo.snapshot_tree(pro.home) - before_home,
                             set())
            test.assertEqual(list(work["copy"].iterdir()), [copied])
            test.assertEqual(_sha(copied.read_bytes()),
                             _sha(jar.read_bytes()))
        basics._assert_file_bindings(test, bindings)
        record["acceptance"] = "PASS"
    finally:
        (pro.logdir / "algebraic-tree-comparison.json").write_text(
            json.dumps(record, sort_keys=True, indent=2) + "\n",
            encoding="utf-8")
        basics._assert_file_bindings(test, bindings)


class AlgebraicTreeSourceControls(unittest.TestCase):
    def test_upstream_source_golden_license_capture_are_bound(self) -> None:
        source = _source(self)
        self.assertEqual(GOLDEN.read_bytes(), b"5\n")
        self.assertEqual(_sha(GOLDEN.read_bytes()), GOLDEN_SHA256)
        self.assertEqual(_sha(LICENSE.read_bytes()), LICENSE_SHA256)
        evidence = json.loads(EVIDENCE.read_bytes())
        self.assertEqual((evidence.get("upstream_revision"),
                          evidence.get("case"), evidence.get("declaration"),
                          evidence.get("action")),
                         ("2c2ebfa8a18a017f023d3681efc98e6731281abd",
                          "cgrun007",
                          "test('cgrun007', normal, compile_and_run, [''])",
                          "normal"))
        self.assertEqual(evidence.get("ways"),
                         {"selected": ["normal"], "expected_normal_passes": 1})
        shape = _check_source_document(self, _capture_doc(self), source)
        self.assertEqual(shape["owner"][2], "main_sat")

    def test_compile_notice_accepts_only_canonical_java_alias(self) -> None:
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            java = root / "jdk/bin/java"
            java.parent.mkdir(parents=True)
            java.write_bytes(b"test placeholder")
            alias = root / "java-alias"
            alias.symlink_to(java)
            notice = (f"Java alias resolves to "
                      f"{java.resolve(strict=True)}\n").encode("utf-8")
            self.assertEqual(_compile_stderr_classification(b"", alias),
                             "empty")
            self.assertEqual(_compile_stderr_classification(notice, alias),
                             "java-alias-notice")
            self.assertIsNone(_compile_stderr_classification(
                notice + b"unexpected\n", alias))
            self.assertIsNone(_compile_stderr_classification(
                b"Java alias resolves to /wrong/java\n", alias))


class NativeAlgebraicTreePipeline(unittest.TestCase):
    def test_cgrun007_matches_fresh_native_and_two_copied_jar_runs(self) -> None:
        _run_pipeline(self)


if __name__ == "__main__":
    unittest.main()
