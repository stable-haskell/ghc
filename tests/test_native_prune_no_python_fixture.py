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
import hashlib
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
from unittest import mock
from types import SimpleNamespace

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


def _owned_prefix(root: Path) -> tuple[Path, Path]:
    """Owned fake installed prefix with matching receipt/index, plus an empty PATH dir.

    Mirrors the native-only setup: a validation receipt bound to the boot
    index, no receipt-bound interpreter, no legacy Python assets, no
    frontend-tools record. Callers add PATH symlinks and the optional
    tools record as their case requires.
    """
    prefix = root / "prefix"
    lib = prefix / "libexec/ghc-jvm"
    share = prefix / "share/ghc-jvm"
    lib.mkdir(parents=True)
    share.mkdir(parents=True)
    doc = b'{"complete":"original document"}'
    index = json.dumps(
        {"docs": [{"path": "docs/Boot.json",
                    "sha256": hashlib.sha256(doc).hexdigest()}]}).encode()
    (share / "docs").mkdir()
    (share / "docs/Boot.json").write_bytes(doc)
    (share / "bootlib.index.json").write_bytes(index)
    (share / "validation-receipt.json").write_text(json.dumps(
        {"schema": 1,
         "index_sha256": hashlib.sha256(index).hexdigest()}),
        encoding="utf-8")
    path_dir = root / "owned-bin"
    path_dir.mkdir()
    return prefix, path_dir


def _store_python() -> Path:
    """Ambient interpreter, strictly resolved; the owned store-backed fixture target."""
    target = Path(sys.executable).resolve(strict=True)
    assert target.is_relative_to(Path("/nix/store")), (
        f"owned store-interpreter fixture needs a /nix/store python: {target}")
    return target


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

    def test_path_interpreters_contribute_store_roots(self) -> None:
        """PATH-enumerated interpreters deny library reads, not just exec.

        Regression control for the denial-builder gap: every recorded
        interpreter executable contributes its resolved store
        runtime/library root to `python_roots` (hence an exact file-read
        subpath deny), with per-recorded-path bounds and no store scan.
        """
        target = _store_python()
        with tempfile.TemporaryDirectory(prefix="prune-no-python-path-roots-") as raw:
            prefix, path_dir = _owned_prefix(Path(raw))
            for name in ("python", "python3"):
                (path_dir / name).symlink_to(target)
            bindings = prune._python_bindings(prefix, str(path_dir))
            self.assertIsNone(bindings.interpreter)
            store_root = prune._store_root(target)
            self.assertEqual(bindings.roots, (store_root,))
            self.assertIn(target, bindings.executables)
            self.assertIn(f'(deny file-read* (subpath "{store_root}"))',
                          bindings.deny_rules)
            for executable in bindings.executables:
                with self.subTest(executable=str(executable)):
                    self.assertIn(f'(deny process-exec (literal "{executable}"))',
                                  bindings.deny_rules)
                    self.assertEqual(prune._store_root(executable.resolve(strict=True)),
                                     store_root)
            self.assertNotIn("/nix/store/*", "\n".join(bindings.deny_rules))

    def test_non_store_interpreter_denied_exactly_without_root(self) -> None:
        """Host-hygiene interpreters scope the claim, never fail the setup.

        A recorded interpreter outside /nix/store keeps its exact
        process-exec deny, gains an exact binary file-read deny, stays
        out of `python_roots`, and is listed in `non_store` so the
        policy scopes the library-read claim instead of pretending
        global coverage. Skips loudly where the platform cannot
        represent executable bits (same probe as the planner gates).
        """
        with tempfile.TemporaryDirectory(prefix="prune-no-python-non-store-") as raw:
            root = Path(raw)
            prefix, path_dir = _owned_prefix(root)
            fake = path_dir / "python3"
            fake.write_bytes(b"#!/bin/sh\nexit 0\n")
            fake.chmod(0o755)
            if not (fake.is_file() and os.access(fake, os.X_OK)):
                self.skipTest(
                    "NOT ACCEPTANCE: source sandbox cannot represent executable "
                    "bits; non-store interpreter path runs in the admitted batch")
            bindings = prune._python_bindings(prefix, str(path_dir))
            resolved = str(fake.resolve(strict=True))
            self.assertIn(fake, bindings.executables)
            self.assertNotIn(Path(resolved), bindings.roots)
            self.assertIn(resolved, bindings.non_store)
            self.assertIn(f'(deny process-exec (literal "{fake}"))',
                          bindings.deny_rules)
            self.assertIn(f'(deny file-read* (literal "{resolved}"))',
                          bindings.deny_rules)
            self.assertFalse(
                [rule for rule in bindings.deny_rules
                 if rule.startswith("(deny file-read* (subpath") and str(path_dir) in rule],
                "non-store interpreter must not gain a library-root deny")

    def test_deny_witness_pins_library_read_coverage(self) -> None:
        """Denial builder and witness cover library reads per recorded path.

        The builder feeds every recorded executable through `_store_root`
        into the file-read denies (exact bound, no store glob), and the
        heavy `_deny_witness` pins that read-rule coverage for the witness
        interpreter plus every recorded helper. Read denial is static rule
        coverage there, not a behavioral read child: no bound file-reader
        binary exists among the recorded inputs, and the scope stays at
        recorded roots/helpers only.
        """
        text = PATH.read_text(encoding="utf-8")
        tree = ast.parse(text)
        segment = ast.get_source_segment(
            text, next(node for node in tree.body if isinstance(node, ast.FunctionDef)
                       and node.name == "_python_bindings"))
        assert segment is not None
        self.assertIn("python_roots.add(_store_root(", segment)
        self.assertIn("python_bins", segment)
        self.assertNotIn("/nix/store/*", segment)
        witness = ast.get_source_segment(
            text, next(node for node in tree.body if isinstance(node, ast.FunctionDef)
                       and node.name == "_deny_witness"))
        assert witness is not None
        for marker in ("python-denied-control", "python-base-control", "PROBE_OUT",
                       "file-read", "python.roots"):
            self.assertIn(marker, witness)

    def test_deny_witness_executes_owned_helper_denial(self) -> None:
        """Execute `_deny_witness` against owned fixtures with a faked child.

        AST text-presence tests missed the `read_rules` prefix bug
        (`startswith("(deny file-read*)")` never matches the generated
        `(deny file-read* (subpath ...` / `(deny file-read* (literal ...`
        rules, so the per-helper loop could never witness anything).
        This test runs the real witness: an owned prefix plus a
        symlinked store-backed ambient interpreter (PATH enumeration
        records it here), bindings from `prune._python_bindings`, and a
        fake `prune.demo.run_child` that succeeds with PROBE_OUT for the
        base-control launcher and fails (nonzero, no probe bytes) for
        the denied-control launcher, distinguished by which profile path
        appears in the launcher argv. The positive control asserts the
        witness passes and that the fixed-prefix `read_rules` selection
        is non-empty with every recorded helper covered (repo checkout
        helpers are auto-recorded, so the loop must iterate: with the
        buggy prefix this assertion fails). The negative control returns
        success for the denied control too and requires AssertionError,
        pinning the exec-denial behavior rather than rule text alone.
        """
        target = _store_python()
        with tempfile.TemporaryDirectory(prefix="prune-deny-witness-exec-") as raw:
            root = Path(raw)
            prefix, path_dir = _owned_prefix(root)
            (path_dir / "python3").symlink_to(target)
            python = prune._python_bindings(prefix, str(path_dir))
            self.assertTrue(python.executables,
                            "owned PATH interpreter must be recorded")
            self.assertTrue(python.helpers,
                            "checkout-oracle helpers must be recorded")
            logdir = root / "log"
            logdir.mkdir()
            work = root / "work"
            work.mkdir()
            parent_profile = root / "parent.sb"
            parent_profile.write_text("(version 1)\n(deny default)\n",
                                      encoding="utf-8")
            restricted = root / "no-python-prune.sb"
            restricted.write_text("(version 1)\n(deny default)\n",
                                  encoding="utf-8")
            pro = SimpleNamespace(env={"PATH": str(path_dir)})

            def _fake_run_child(test, logdir_arg, label, argv, cwd,
                                timeout, env, tee_output=True):
                joined = " ".join(str(arg) for arg in argv)
                result = SimpleNamespace(args=list(argv))
                if str(restricted) in joined:
                    result.returncode = 1
                    result.stdout = b""
                    result.stderr = b"sb: deny\n"
                elif str(parent_profile) in joined:
                    result.returncode = 0
                    result.stdout = prune.PROBE_OUT
                    result.stderr = b""
                else:
                    raise AssertionError(
                        f"unexpected witness launcher: {argv!r}")
                return result

            def _fake_run_child_denied_runs(test, logdir_arg, label, argv,
                                            cwd, timeout, env,
                                            tee_output=True):
                result = SimpleNamespace(args=list(argv), returncode=0,
                                         stdout=prune.PROBE_OUT,
                                         stderr=b"")
                return result

            with mock.patch.object(prune.demo, "run_child",
                                   side_effect=_fake_run_child):
                prune._deny_witness(self, pro, logdir, work,
                                    parent_profile, restricted, python)
            read_rules = [rule for rule in python.deny_rules
                          if rule.startswith("(deny file-read*")]
            self.assertTrue(read_rules,
                            "witness file-read rule selection is empty")
            for helper in python.helpers:
                with self.subTest(helper=str(helper)):
                    self.assertTrue(
                        any(str(helper) in rule for rule in read_rules),
                        f"recorded Python helper lacks a file-read deny: "
                        f"{helper}\nlog: {logdir}")
            with mock.patch.object(prune.demo, "run_child",
                                   side_effect=_fake_run_child_denied_runs):
                with self.assertRaises(AssertionError):
                    prune._deny_witness(self, pro, logdir, work,
                                        parent_profile, restricted, python)

    def test_prune_evidence_files_frontend_tools_conditional(self) -> None:
        """Evidence dict binds `frontend_tools_path` only when the file exists."""
        with tempfile.TemporaryDirectory(prefix="prune-evidence-files-") as raw:
            root = Path(raw)
            stable = {"caller_profile": root / "parent.sb"}
            stable["caller_profile"].write_bytes(b"(version 1)\n(deny default)\n")
            module = root / "test_module.py"
            module.write_text("# probe\n", encoding="utf-8")
            restricted = root / "no-python-prune.sb"
            restricted.write_text("(version 1)\n(deny default)\n", encoding="utf-8")
            planner = root / "metadata-planner"
            planner.write_bytes(b"\x7fELF")
            source = root / "Main.hs"
            source.write_text("module Main where\n", encoding="utf-8")
            receipt = root / "receipt.json"
            receipt.write_text("{}", encoding="utf-8")
            tools = root / "frontend-tools-path.txt"
            got_absent = prune._prune_evidence_files(
                dict(stable), module, stable["caller_profile"], restricted,
                planner, [source],
                {"python_validation_receipt": receipt, "frontend_tools_path": tools})
            self.assertNotIn("frontend_tools_path", got_absent)
            tools.write_text(str(root) + "\n", encoding="utf-8")
            got_present = prune._prune_evidence_files(
                dict(stable), module, stable["caller_profile"], restricted,
                planner, [source],
                {"python_validation_receipt": receipt, "frontend_tools_path": tools})
            self.assertEqual(got_present["frontend_tools_path"], tools)
            # Present case adds exactly the tools binding, nothing else.
            self.assertEqual(
                {name: path for name, path in got_present.items()
                 if name != "frontend_tools_path"},
                got_absent)
            self.assertEqual(list(got_present),
                             ["caller_profile", "no_python_prune_test_module",
                              "parent_compiler_profile", "no_python_prune_profile",
                              "installed_prune_planner", "installed_prune_planner_sha256",
                              "generated_source_0", "python_validation_receipt",
                              "frontend_tools_path"])
            self.assertEqual(got_present["installed_prune_planner_sha256"],
                             planner.parent / prune.PLANNER_SHA_REL.name)
            self.assertEqual(stable, {"caller_profile": root / "parent.sb"})

    def test_record_prune_inputs_full_evidence_shape(self) -> None:
        """COMPLETE setup/evidence path on mock-light owned fixtures.

        Both tools-record cases run `_python_bindings` plus
        `_record_prune_inputs` end to end: planner binding and digest,
        deny counts, and the exact policy key set; every binding
        re-verifies via `basics._assert_file_bindings`. The absent case is
        the native-only regression: it must hash without the legacy
        tools record, and differ from the present case by exactly the
        `frontend_tools_path` binding.
        """
        target = _store_python()
        with tempfile.TemporaryDirectory(prefix="prune-full-evidence-") as raw:
            root = Path(raw)
            prefix, path_dir = _owned_prefix(root)
            for name in ("python", "python3"):
                (path_dir / name).symlink_to(target)
            tools = prefix / "libexec/ghc-jvm/frontend-tools-path.txt"
            logdir = root / "log"
            logdir.mkdir()
            parent_profile = root / "parent.sb"
            parent_profile.write_text("(version 1)\n(deny default)\n", encoding="utf-8")
            restricted = root / "no-python-prune.sb"
            restricted.write_text("(version 1)\n(deny default)\n", encoding="utf-8")
            planner = prefix / "libexec/ghc-jvm/metadata-planner"
            planner.write_bytes(b"\x7fELFnative-planner-bytes")
            digest = hashlib.sha256(planner.read_bytes()).hexdigest()
            (planner.parent / prune.PLANNER_SHA_REL.name).write_text(
                digest + "\n", encoding="utf-8")
            source = root / "Main.hs"
            source.write_text("module Main where\nmain = putStrLn 1\n", encoding="utf-8")
            pro = SimpleNamespace(
                profile=parent_profile, cli=root / "cli", java=root / "java",
                jdk_record=root / "jdk.record", jdk_release=root / "jdk.release")
            for name in ("cli", "java", "jdk.record", "jdk.release"):
                (root / name).write_bytes(b"owned-" + name.encode())
            commands = {"compile": ["cli", "--prune"],
                        "required_compile_launcher": ["sandbox", "cli", "--prune"]}
            got: dict[str, dict[str, dict[str, str]]] = {}
            for case in ("absent", "present"):
                with self.subTest(case=case):
                    if case == "present":
                        tools.write_text(str(path_dir) + "\n", encoding="utf-8")
                    python = prune._python_bindings(prefix, str(path_dir))
                    bindings = prune._record_prune_inputs(
                        self, pro, logdir, planner, digest, python,
                        parent_profile, restricted, commands, [source])
                    prune.basics._assert_file_bindings(self, bindings)
                    self.assertEqual(bindings["installed_prune_planner"]["sha256"], digest)
                    policy = json.loads(
                        (logdir / "no-python-prune-policy.json").read_text(encoding="utf-8"))
                    self.assertEqual(
                        set(policy),
                        {"scope", "prune_planner_digest", "python_exec_denied",
                         "python_runtime_and_recorded_library_roots_denied",
                         "non_store_interpreters_exec_and_binary_denied_only",
                         "installed_and_checkout_python_helpers_denied",
                         "legacy_python_assets_in_prefix", "legacy_assets_required_for_proof",
                         "recorded_interpreter", "path_clearing", "counterfactual",
                         "metadata_pruning_transport_S1", "normal_non_prune_path",
                         "asset_only_selection", "validator_boot_routes"})
                    # Store-backed owned interpreters: no non-store scope entry.
                    self.assertEqual(policy["non_store_interpreters_exec_and_binary_denied_only"], [])
                    self.assertEqual(python.non_store, ())
                    self.assertEqual(policy["prune_planner_digest"], digest)
                    self.assertEqual(policy["python_exec_denied"],
                                     [str(path) for path in python.executables])
                    self.assertEqual(policy["python_runtime_and_recorded_library_roots_denied"],
                                     [str(path) for path in python.roots])
                    self.assertEqual(policy["installed_and_checkout_python_helpers_denied"],
                                     [str(path) for path in python.helpers])
                    self.assertIsNone(policy["recorded_interpreter"])
                    self.assertFalse(policy["legacy_assets_required_for_proof"])
                    self.assertEqual(policy["legacy_python_assets_in_prefix"], [])
                    self.assertGreater(len(python.executables), 0)
                    self.assertGreater(len(python.roots), 0)
                    self.assertEqual(
                        len([rule for rule in python.deny_rules
                             if rule.startswith("(deny process-exec")]),
                        len(python.executables))
                    for denied_root in python.roots:
                        self.assertIn(
                            f'(deny file-read* (subpath "{denied_root}"))',
                            python.deny_rules)
                    self.assertTrue((logdir / "inputs.json").is_file())
                    got[case] = bindings
            self.assertEqual(set(got["present"]) - set(got["absent"]),
                             {"frontend_tools_path"})
            self.assertEqual(
                {name: binding for name, binding in got["present"].items()
                 if name != "frontend_tools_path"},
                got["absent"])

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
