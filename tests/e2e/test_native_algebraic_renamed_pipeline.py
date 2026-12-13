#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Renamed-shape executable acceptance for the bounded algebraic family.

Pure-source controls (no heavy lease needed):
  python3 -B tests/e2e/test_native_algebraic_renamed_pipeline.py RenamedAlgebraicSourceControls -v

Executable acceptance (admitted heavy controller only):
  python3 -B tests/e2e/test_native_algebraic_renamed_pipeline.py NativeRenamedTreePipeline.test_renamed_matches_fresh_native_and_two_copied_jar_runs -v

The renamed fixture (Grove/Tip/Fork/depth) keeps the exact 1-field/2-field
tree + recursive pattern-match shape of cgrun007 with different spellings,
so the identity-generalized compiler gates must accept it. The pipeline
below is the maintained runnable oracle: fresh native GHC vs installed
native CLI with --save-main-jstg receipt/source/JAR binding, real
runMainIO entry, renamed worker/function IDs and constructor tags/shape,
native exact 5LF, installed compile output, and two copied-only JAR runs.
No historical capture bytes are required: the installed capture is fresh
and bound by its own receipt.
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


basics = _load("installed_cli_basics_for_algebraic_renamed",
               ROOT / "tests/e2e/test_native_installed_cli_basics.py")
native_reference = _load("reference_tools_for_algebraic_renamed",
                          ROOT / "tests/e2e/native_reference_tools.py")
native_compile = _load("compiler_runner_for_algebraic_renamed",
                       ROOT / "tests/e2e/test_native_fp_negate_pipeline.py")
common, demo = basics.common, basics.demo

FIXTURE_DIR = ROOT / "tests/e2e/fixtures/native-algebraic-next"
SOURCE = FIXTURE_DIR / "TreeHeightRenamed.hs"
GOLDEN = FIXTURE_DIR / "TreeHeightRenamed.stdout"

SOURCE_SHA256 = "71b29d81e68dd8b73c90014dc189486ecf011bb213c405e3333dd71546514185"
GOLDEN_SHA256 = "f0b5c2c2211c8d67ed15e75e656c7862d086e9245420892a7de62cd9ec582a06"

SOURCE_NAME = "TreeHeightRenamed.hs"
JAR_NAME = "TreeHeightRenamed.jar"
DOC_NAME = "Main.jstg.json"
RECEIPT_NAME = "receipt.json"
LINK_NAME = "hs/main/Main.link.json"
COMPILE_TIMEOUT = 300


def _sha(data: bytes) -> str:
    return common._sha(data)


def _source(test: unittest.TestCase) -> bytes:
    raw = SOURCE.read_bytes()
    test.assertEqual(_sha(raw), SOURCE_SHA256,
                     "renamed algebraic fixture source changed")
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
    # Renamed constructors: Tip (1-field) and Fork (2-field) workers exist.
    for name in ("Tip", "Fork"):
        matches = [key for key in by_name
                   if key[0] == "Main" and key[1] == name]
        test.assertTrue(matches, f"renamed constructor worker {name} missing")
    # Recursive depth: one-arg reentrant closure casing on Grove.
    depth = [pair for key, pair in by_name.items()
             if key[0] == "Main" and key[1] == "depth"]
    test.assertEqual(len(depth), 1, "depth binding must be unique")
    group, binding = depth[0]
    test.assertTrue(group.get("rec"), "depth must be recursive")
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
        # Renamed constructor callable identity: Tip/Fork as global labelled
        # function methods with exact arity and representation shape.
        callables = {(row.get("id", {}).get("module"),
                      row.get("id", {}).get("name")): row for row in labelled}
        for name, arity, arg_reps in (("Tip", 1, ["lifted"]),
                                      ("Fork", 2, ["lifted", "lifted"])):
            row = callables.get(("Main", name))
            test.assertIsNotNone(
                row, f"renamed constructor worker Main.{name} missing from labelled bindings")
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
        # Static lifetime: TyCon vocabulary ($tc names), never bare
        # constructor worker names; constructor static identity lives in
        # the link constructors table (Main Tip tag 1, Main Fork tag 2).
        statics = link.get("statics", [])
        test.assertTrue(statics, "link must record static identities")
        static_names = {row.get("id", {}).get("name") for row in statics
                        if isinstance(row, dict)}
        test.assertIn("$tc'Tip", static_names)
        test.assertIn("$tc'Fork", static_names)
        ctors = link.get("constructors")
        test.assertIsInstance(ctors, list)
        ctor_rows = {(row.get("id", {}).get("module"),
                     row.get("id", {}).get("name"), row.get("tag"))
                    for row in ctors if isinstance(row, dict)}
        test.assertIn(("Main", "Tip", 1), ctor_rows)
        test.assertIn(("Main", "Fork", 2), ctor_rows)
        # Explicit-stack carrier: the standalone JAR bundles the RTS Fiber.
        fiber = [name for name in names
                 if name.endswith("ghcjvm/rts/Fiber.class")]
        test.assertTrue(fiber,
                        "standalone JAR must bundle the explicit-stack RTS")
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
    pro = basics._prologue(test, "renamed-tree")
    work_names = ("native", "native-tmp", "native-home", "installed", "copy")
    work = {name: demo.fresh_work(test, f"renamed-tree-{name}-")
            for name in work_names}
    for path in (work["native"], work["installed"]):
        (path / SOURCE_NAME).write_bytes(source)
    native_env = basics._sealed_env(test, work["native-tmp"],
                                    work["native-home"])
    native_profile = pro.logdir / "native-reference-tools.sb"
    native_reference.build_profile(pro.profile, native_profile,
                                   ghc=basics.PINNED_GHC,
                                   expected_ghc_sha256=basics.PINNED_GHC_SHA256)
    native_bin = work["native"] / "native-renamed"
    jar = work["installed"] / JAR_NAME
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
              "claim": "one renamed Grove/Tip/Fork/depth O0 source only; "
                       "no broader compatibility claim"}
    try:
        print("[renamed-tree] compile fresh pinned native GHC", flush=True)
        native_build = native_compile._run_compiler(
            test, pro.logdir, "native-compile",
            commands["native_compile"], work["native"], COMPILE_TIMEOUT,
            native_env, native_profile)
        demo.retain_build(pro.logdir, "native",
                          work["native"] / SOURCE_NAME, native_bin)
        test.assertEqual(native_build.returncode, 0,
                         "fresh pinned native renamed compile failed")
        native_run = common._run_native_oracle(
            test, pro.logdir / "native-run", commands["native_run"],
            native_bin, work["native-home"])
        test.assertIsNone(native_run.ended)
        test.assertEqual((native_run.status, native_run.stdout,
                          native_run.stderr), (0, expected, b""),
                         "fresh native renamed output differs from golden")
        record["native_compile"] = {"returncode": 0}
        record["native_run"] = {"returncode": 0,
                                "stdout_sha256": _sha(native_run.stdout)}

        print("[renamed-tree] compile through installed "
              "candidate at original -O0", flush=True)
        installed_build = basics._compile(test, pro, "installed-compile",
                                          commands["installed_compile"],
                                          work["installed"])
        demo.retain_build(pro.logdir, "installed",
                          work["installed"] / SOURCE_NAME, jar)
        demo.retain_build(pro.logdir, "capture", capture / DOC_NAME,
                          capture / RECEIPT_NAME)
        test.assertEqual(installed_build.returncode, 0,
                         "installed renamed compile failed; preserve "
                         "source-bound refusal evidence")
        test.assertEqual(installed_build.stdout,
                         f"Compiling {SOURCE_NAME}\nLinking {JAR_NAME}\n".encode("utf-8"))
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
            print(f"[renamed-tree] copied-only JAR launch {attempt}",
                  flush=True)
            run = basics._run_jar(test, pro, f"copied-jar-{attempt}",
                                  commands["copied_jar_run"], work["copy"])
            record["copied_jar_runs"].append(
                {"returncode": run.returncode,
                 "stdout_sha256": _sha(run.stdout),
                 "stderr_sha256": _sha(run.stderr)})
            test.assertEqual((run.returncode, run.stdout, run.stderr),
                             (0, expected, b""),
                             "copied renamed JAR launch differs from golden")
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
        (pro.logdir / "renamed-tree-comparison.json").write_text(
            json.dumps(record, sort_keys=True, indent=2) + "\n",
            encoding="utf-8")
        basics._assert_file_bindings(test, bindings)


class RenamedAlgebraicSourceControls(unittest.TestCase):
    def test_source_pinned(self) -> None:
        raw = SOURCE.read_bytes()
        self.assertEqual(_sha(raw), SOURCE_SHA256,
                         "renamed algebraic fixture source changed")

    def test_golden_matches_cgrun007_shape(self) -> None:
        raw = GOLDEN.read_bytes()
        self.assertEqual(_sha(raw), GOLDEN_SHA256,
                         "renamed golden changed (must stay byte-identical to cgrun007 '5')")
        self.assertEqual(raw, b"5\n")

    def test_renamed_spellings_present(self) -> None:
        text = SOURCE.read_text()
        for spelling in ("Grove", "Tip", "Fork", "depth", "our_grove"):
            self.assertIn(spelling, text)

    def test_old_spellings_absent(self) -> None:
        text = SOURCE.read_text()
        for spelling in ("Leaf", "Branch", "height", "Tree"):
            self.assertNotIn(spelling, text)

    def test_bounded_shape_preserved(self) -> None:
        text = SOURCE.read_text()
        # 1-field constructor arm, 2-field constructor arm, recursive match.
        self.assertIn("Tip _", text)
        self.assertIn("Fork g1 g2", text)
        self.assertIn("max (depth g1) (depth g2)", text)


class NativeRenamedTreePipeline(unittest.TestCase):
    def test_renamed_matches_fresh_native_and_two_copied_jar_runs(self) -> None:
        _run_pipeline(self)


if __name__ == "__main__":
    unittest.main()
