# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Tiny fixture/source-integrity controls for the --prune no-Python lane.

Covers tests/e2e/test_native_prune_no_python_pipeline.py with pure
controls only: source-constant exactness, --prune argv shape, planner
digest-record shape, profile append/consistency, denial-builder
provenance (records, never a store scan), heavy-leg scope markers, and
the unleased direct-script skip. No compilation, no GHC, no JVM, no
sandbox, no lease: every test here runs without any heavy admission.

Never load the compiler/harness helpers: the module under test is loaded
read-only via importlib, and only its pure helpers (path validation,
profile derivation, planner-digest parsing) are exercised, against tiny
owned fixtures plus AST/source-text assertions.
"""
from __future__ import annotations

import ast
import importlib.util
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

PATH = Path(__file__).resolve().parent / "e2e/test_native_prune_no_python_pipeline.py"
SPEC = importlib.util.spec_from_file_location("prune_no_python_pipeline_under_test", PATH)
assert SPEC and SPEC.loader
prune = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(prune)


def _require_exec_bits(test: unittest.TestCase) -> None:
    """Skip planner-gate tests where the platform cannot represent exec bits.

    The installed-planner gate honestly requires a real executable bit
    (`os.access(X_OK)`); some source sandboxes interpose on exec permission
    checks, so a chmod-755 fixture file still reports non-executable there.
    Skipping LOUDLY preserves the strict gate for the admitted batch (where
    the sibling executable gates already run) instead of weakening it to fit
    this sandbox.
    """
    with tempfile.TemporaryDirectory(prefix="prune-exec-probe-") as raw:
        probe = Path(raw) / "probe"
        probe.write_bytes(b"\x7fELF")
        probe.chmod(0o755)
        if not (probe.is_file() and os.access(probe, os.X_OK)):
            test.skipTest(
                "NOT ACCEPTANCE: source sandbox cannot represent executable "
                "bits; planner executable gate runs in the admitted batch")


def _heavy_sources() -> dict[str, str]:
    text = PATH.read_text(encoding="utf-8")
    tree = ast.parse(text)
    target = next(node for node in tree.body if isinstance(node, ast.ClassDef)
                  and node.name == "NativePruneNoPythonPipeline")
    return {node.name: ast.get_source_segment(text, node)
            for node in target.body if isinstance(node, ast.FunctionDef)}


class PruneNoPythonFixtureTests(unittest.TestCase):
    def test_e2e_module_present_and_heavy_gated(self) -> None:
        self.assertTrue(PATH.is_file())
        text = PATH.read_text(encoding="utf-8")
        self.assertIn("GHC_JVM_NATIVE_PLAN_LEASED", text)
        self.assertIn("GHC_JVM_DEMO_CMD", text)
        self.assertIn("GHC_JVM_TEST_COMPILER_PROFILE", text)
        self.assertIn("NOT ACCEPTANCE", text)

    def test_source_constants_exact(self) -> None:
        self.assertEqual(prune.EXPECTED, b"Hello JVM!\n")
        self.assertEqual(len(prune.EXPECTED), 11)
        self.assertEqual(prune.CHANGED_OUT, b"Hello Again!\n")
        self.assertEqual(len(prune.CHANGED_OUT), 13)
        self.assertIn("-- SPDX-License-Identifier: Apache-2.0\n", prune.MAIN_SRC)
        self.assertIn("import Greeting (greeting)\n", prune.MAIN_SRC)
        self.assertIn("main = putStrLn greeting\n", prune.MAIN_SRC)
        self.assertIn("module Greeting (greeting) where\n", prune.GREETING_SRC)
        self.assertIn('greeting = "Hello JVM!"\n', prune.GREETING_SRC)
        self.assertIn('greeting = "Hello Again!"\n', prune.CHANGED_GREETING_SRC)
        self.assertNotEqual(prune.GREETING_SRC, prune.CHANGED_GREETING_SRC)

    def test_prune_argv_shape(self) -> None:
        text = PATH.read_text(encoding="utf-8")
        argv_hits = re.findall(
            r'\[str\(pro\.cli\), "\+RTS", "-M384m", "-RTS", "-O1",\s*"--prune", "Main\.hs", "-o", "Main\.jar"\]',
            text)
        self.assertGreaterEqual(len(argv_hits), 2,
                                "every heavy leg must compile through the exact bounded --prune argv")
        self.assertEqual(prune.PRUNE_COMPILE_TIMEOUT, 1800)

    def test_planner_record_names_and_digest_shape(self) -> None:
        self.assertEqual(str(prune.PLANNER_REL), "libexec/ghc-jvm/metadata-planner")
        self.assertEqual(str(prune.PLANNER_SHA_REL), "libexec/ghc-jvm/metadata-planner.sha256")
        self.assertEqual(prune._parse_planner_digest("0" * 64 + "\n"), "0" * 64)
        for bad in ("", "0" * 64, "0" * 63 + "\n", "0" * 65 + "\n",
                    "G" * 64 + "\n", "0" * 64 + " \n", "0" * 64 + "\n\n"):
            with self.subTest(record=bad):
                with self.assertRaisesRegex(ValueError, "digest record"):
                    prune._parse_planner_digest(bad)

    def test_planner_gate_refusals_before_children(self) -> None:
        _require_exec_bits(self)
        with tempfile.TemporaryDirectory(prefix="prune-planner-gate-") as raw:
            root = Path(raw)
            logdir = root / "log"
            logdir.mkdir()
            cli = root / "prefix" / "bin" / "native-cli"
            cli.parent.mkdir(parents=True)
            cli.write_bytes(b"\x7fELF" + b"\x00" * 64)
            cli.chmod(0o755)
            planner = root / "prefix" / prune.PLANNER_REL
            sha_record = root / "prefix" / prune.PLANNER_SHA_REL
            with self.subTest(case="missing planner"):
                with self.assertRaises(AssertionError):
                    prune._require_prune_planner(self, cli, logdir)
            planner.parent.mkdir(parents=True, exist_ok=True)
            planner.write_bytes(b"\x7fELFnative-planner-bytes")
            planner.chmod(0o755)
            with self.subTest(case="missing digest record"):
                with self.assertRaises(AssertionError):
                    prune._require_prune_planner(self, cli, logdir)
            sha_record.write_text("0" * 64 + "\n", encoding="utf-8")
            with self.subTest(case="digest mismatch"):
                with self.assertRaisesRegex(AssertionError, "does not bind"):
                    prune._require_prune_planner(self, cli, logdir)
            digest = __import__("hashlib").sha256(planner.read_bytes()).hexdigest()
            sha_record.write_text(digest + "\n", encoding="utf-8")
            found, bound = prune._require_prune_planner(self, cli, logdir)
            self.assertEqual((found, bound), (planner, digest))
            self.assertTrue((logdir / "planner.provenance.txt").is_file())

    def test_planner_gate_refuses_script_wrapper(self) -> None:
        _require_exec_bits(self)
        with tempfile.TemporaryDirectory(prefix="prune-planner-wrapper-") as raw:
            root = Path(raw)
            logdir = root / "log"
            logdir.mkdir()
            cli = root / "prefix" / "bin" / "native-cli"
            cli.parent.mkdir(parents=True)
            cli.write_bytes(b"\x7fELF" + b"\x00" * 64)
            cli.chmod(0o755)
            planner = root / "prefix" / prune.PLANNER_REL
            planner.parent.mkdir(parents=True, exist_ok=True)
            planner.write_bytes(b"#!/usr/bin/env python3\nprint('wrapped')\n")
            planner.chmod(0o755)
            (root / "prefix" / prune.PLANNER_SHA_REL).write_text(
                __import__("hashlib").sha256(planner.read_bytes()).hexdigest() + "\n",
                encoding="utf-8")
            with self.assertRaisesRegex(AssertionError, "must be a native executable"):
                prune._require_prune_planner(self, cli, logdir)

    def test_native_only_bindings_require_no_legacy_python_assets(self) -> None:
        with tempfile.TemporaryDirectory(prefix="prune-no-python-native-only-") as raw:
            root = Path(raw)
            prefix = root / "prefix"
            lib = prefix / "libexec/ghc-jvm"
            share = prefix / "share/ghc-jvm"
            lib.mkdir(parents=True)
            share.mkdir(parents=True)
            doc = b'{"complete":"original document"}'
            index = json.dumps(
                {"docs": [{"path": "docs/Boot.json",
                            "sha256": __import__("hashlib").sha256(doc).hexdigest()}]}).encode()
            (share / "docs").mkdir()
            (share / "docs/Boot.json").write_bytes(doc)
            (share / "bootlib.index.json").write_bytes(index)
            (share / "validation-receipt.json").write_text(json.dumps(
                {"schema": 1,
                 "index_sha256": __import__("hashlib").sha256(index).hexdigest()}),
                encoding="utf-8")
            path_dir = root / "empty-bin"
            path_dir.mkdir()
            bindings = prune._python_bindings(prefix, str(path_dir))
            self.assertIsNone(bindings.interpreter)
            self.assertEqual(bindings.roots, ())
            self.assertEqual(bindings.executables, ())
            self.assertTrue(bindings.deny_rules,
                            "checkout-oracle helper denies must remain even with no recorded interpreter")
            self.assertTrue(all(rule.startswith("(deny ") for rule in bindings.deny_rules))
            with self.subTest(case="receipt/index mismatch still refused"):
                (share / "validation-receipt.json").write_text(json.dumps(
                    {"schema": 1, "index_sha256": "0" * 64}), encoding="utf-8")
                with self.assertRaisesRegex(AssertionError, "does not match"):
                    prune._python_bindings(prefix, str(path_dir))

    def test_safe_literal_and_store_root_refusals(self) -> None:
        with tempfile.TemporaryDirectory(prefix="prune-no-python-paths-") as raw:
            root = Path(raw)
            target = root / "tool"
            target.write_bytes(b"x")
            self.assertEqual(prune._safe_literal(target), str(target))
            for bad in (Path("relative/tool"), Path('/tmp/a"b'), Path("/tmp/a\\b"),
                        Path("/tmp/a\nb"), Path("/tmp/a\rb"), Path("/tmp/a\x00b")):
                with self.subTest(path=str(bad)):
                    with self.assertRaisesRegex(AssertionError, "unsafe absolute sandbox path"):
                        prune._safe_literal(bad)
            with self.assertRaisesRegex(AssertionError, "outside /nix/store"):
                prune._store_root(target)

    def test_denial_builder_uses_records_not_store_scan(self) -> None:
        text = PATH.read_text(encoding="utf-8")
        tree = ast.parse(text)
        fn = next(node for node in tree.body if isinstance(node, ast.FunctionDef)
                  and node.name == "_python_bindings")
        segment = ast.get_source_segment(text, fn)
        assert segment is not None
        self.assertIn("validation-receipt.json", segment)
        self.assertIn("_store_root", segment)
        self.assertNotIn("/nix/store/*", segment)
        self.assertNotIn("rglob(\"*python*\")", segment)

    def test_heavy_scope_markers(self) -> None:
        methods = _heavy_sources()
        self.assertEqual(set(methods), {"test_prune_no_python_fresh_changed",
                                        "test_prune_no_python_failure_atomicity"})
        text = PATH.read_text(encoding="utf-8")
        tree = ast.parse(text)
        helpers = {node.name: ast.get_source_segment(text, node)
                   for node in tree.body if isinstance(node, ast.FunctionDef)}
        for name, source in methods.items():
            assert source is not None
            with self.subTest(leg=name):
                self.assertIn("_admitted_setup", source)
                self.assertIn("_deny_witness", source)
                self.assertIn("_prune_compile", source)
                self.assertIn("required_compile_launcher", source)
                self.assertIn("--prune", source)
                self.assertNotIn("demo.run_child", source)
                self.assertNotIn("basics._compile(", source)
                self.assertNotIn("fixtures", source)
        assert helpers["_admitted_setup"] is not None
        for marker in ("basics._prologue", "_require_prune_planner",
                       "_python_bindings", "_restricted_profile"):
            self.assertIn(marker, helpers["_admitted_setup"])
        assert helpers["_deny_witness"] is not None
        for marker in ("python-denied-control", "python-base-control", "PROBE_OUT"):
            self.assertIn(marker, helpers["_deny_witness"])
        self.assertIn("metadata_pruning_transport_S1", text)
        self.assertIn("legacy_assets_required_for_proof", text)
        self.assertIn("PATH retained", text)

    def test_restricted_profile_keeps_deny_default(self) -> None:
        with tempfile.TemporaryDirectory(prefix="prune-profile-shape-") as raw:
            root = Path(raw)
            base = root / "parent.sb"
            output = root / "no-python-prune.sb"
            original = "(version 1)\n(deny default)\n"
            base.write_text(original, encoding="utf-8")
            denies = ['(deny process-exec (literal "/nix/store/python"))']
            prune._restricted_profile(self, base, output, denies)
            self.assertEqual(base.read_text(encoding="utf-8"), original)
            self.assertTrue(output.read_text(encoding="utf-8").endswith("\n".join(denies) + "\n"))
            with self.subTest(case="caller profile without deny-default refused"):
                base.write_text("(version 1)\n", encoding="utf-8")
                with self.assertRaisesRegex(AssertionError, "deny-default"):
                    prune._restricted_profile(self, base, output, denies)

    def test_direct_script_reports_unleased_skip(self) -> None:
        root = Path(tempfile.mkdtemp(prefix="prune-no-python-direct-"))
        self.addCleanup(shutil.rmtree, str(root), True)
        result = subprocess.run(
            [sys.executable, "-B", str(PATH), "-v"], cwd=str(root),
            env={"HOME": str(root), "LC_ALL": "C"},
            capture_output=True, text=True, timeout=120, check=False,
        )
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout, "")
        self.assertIn("test_prune_no_python_fresh_changed", result.stderr)
        self.assertIn("test_prune_no_python_failure_atomicity", result.stderr)
        self.assertIn("NOT ACCEPTANCE", result.stderr)
        self.assertIn("OK (skipped=", result.stderr)


if __name__ == "__main__":
    unittest.main()
