#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Focused tests for executable-only link metadata pruning.

The production Linker validation prepass is an integration responsibility:
these tests cover the deterministic archive transform and its graph roots,
plus refusals needed to prevent malformed input from being silently hidden.
"""
from __future__ import annotations

import hashlib
import importlib.util
import io
import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "prune_executable_metadata.py"
SPEC = importlib.util.spec_from_file_location("prune_executable_metadata", SCRIPT)
assert SPEC is not None and SPEC.loader is not None
pruner = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = pruner
SPEC.loader.exec_module(pruner)

# Reuse the maintained installed source-to-JAR suite's exact fixtures,
# sanitized environments, owned child process groups, logging, and sandbox.
DEMO_TEST = ROOT / "tests" / "e2e" / "test_source_to_jar_demo.py"
DEMO_SPEC = importlib.util.spec_from_file_location("source_to_jar_demo_for_prune", DEMO_TEST)
assert DEMO_SPEC is not None and DEMO_SPEC.loader is not None
demo = importlib.util.module_from_spec(DEMO_SPEC)
sys.modules[DEMO_SPEC.name] = demo
DEMO_SPEC.loader.exec_module(demo)

sys.path.insert(0, str(ROOT / "scripts"))
DRIVER_SPEC = importlib.util.spec_from_file_location(
    "ghc_jvm_for_prune_hook", ROOT / "scripts" / "ghc_jvm.py"
)
assert DRIVER_SPEC is not None and DRIVER_SPEC.loader is not None
driver = importlib.util.module_from_spec(DRIVER_SPEC)
sys.modules[DRIVER_SPEC.name] = driver
DRIVER_SPEC.loader.exec_module(driver)

RTS_ABI = "ghc-jvm-rts-0.4-draft"
ENTRY = {
    "declaring_module": "Main",
    "entry": {"entity": "binding", "module": ":Main", "name": "main",
              "ns": "v", "unit": "main"},
    "io": True,
    "schema": 1,
}


def ident(module: str, name: str, *, unit: str = "main", ordinal: int | None = None) -> dict[str, object]:
    value: dict[str, object] = {
        "entity": "binding", "module": module, "name": name,
        "ns": "v", "unit": unit,
    }
    if ordinal is not None:
        value["ord"] = ordinal
    return value


def manifest(module: str, class_name: str, bindings: list[dict[str, object]],
             *, constructors: list[dict[str, object]] | None = None,
             static_defs: list[dict[str, object]] | None = None) -> dict[str, object]:
    return {
        "bindings": bindings,
        "class": class_name,
        "constructors": constructors or [],
        "format": "ghc-jvm-link",
        "imports": [{"id": ident("Unused", "slot"), "arity": 1,
                     "arg_reps": ["lifted"], "result_reps": ["lifted"]}],
        "module": module,
        "rts_abi": RTS_ABI,
        "statics": [{"id": ident(module, "static"), "kind": "static"}],
        "static_defs": static_defs or [],
        "unit": "main",
        "version": 2,
    }


def sample_entries(*, malformed_unreachable: bool = False,
                   duplicate_unreachable: bool = False,
                   include_flush: bool = True,
                   caf_root: bool = False,
                   static_cycle: bool = False,
                   abi: str = RTS_ABI,
                   flush_identity: dict[str, object] | None = None) -> list[tuple[str, bytes]]:
    root_id = ident(":Main", "main", ordinal=None)
    flush_id = flush_identity or {
        "entity": "binding", "unit": "ghc-internal",
        "module": "GHC.Internal.TopHandler", "name": "flushStdHandles", "ns": "v",
    }
    leaf_id = ident("Main", "leaf")
    static_id = ident("Main", "static")
    second_static_id = ident("Main", "static2")
    dead_id = ident("Main", "dead")
    ctor_id = {
        "entity": "constructor", "unit": "main", "module": "Main",
        "name": "Pair", "ns": "d",
    }
    root = {"id": root_id, "kind": "caf" if caf_root else "function", "label": 0, "arity": 1,
            "arg_reps": [], "result_reps": ["lifted"],
            "refs": [static_id, leaf_id, ctor_id]}
    flush = {"id": flush_id, "kind": "function", "label": 1, "arity": 1,
             "arg_reps": [], "result_reps": ["lifted"], "refs": []}
    leaf = {"id": leaf_id, "kind": "function", "label": 2, "arity": 0,
            "arg_reps": [], "result_reps": [], "refs": []}
    static = {"id": static_id, "kind": "static", "refs": []}
    second_static = {"id": second_static_id, "kind": "static", "refs": []}
    dead = {"id": dead_id, "kind": "function", "label": 3, "arity": 0,
            "arg_reps": [], "result_reps": [], "refs": []}
    if malformed_unreachable:
        dead.pop("id")
    bindings = [root, leaf, static, dead]
    if static_cycle:
        bindings.append(second_static)
    if duplicate_unreachable:
        bindings.append(dict(dead))
    main = manifest(
        "Main", "hs/main/Main", bindings,
        constructors=[{"id": ctor_id, "tag": 1, "field_reps": ["lifted"]}],
        static_defs=(
            [
                {"id": static_id, "con": ctor_id,
                 "args": [{"static": second_static_id, "kind": "binding"}]},
                {"id": second_static_id, "con": ctor_id,
                 "args": [{"static": static_id, "kind": "binding"}]},
                {"id": dead_id, "con": ctor_id, "args": [{"word": "7"}]},
            ] if static_cycle else [
                {"id": static_id, "con": ctor_id,
                 "args": [{"static": leaf_id, "kind": "binding"}]},
                {"id": dead_id, "con": ctor_id, "args": [{"word": "7"}]},
            ]
        ),
    )
    main["rts_abi"] = abi
    entries = [
        ("META-INF/ghcjvm/entry.json", pruner._canonical(ENTRY).encode()),
        ("hs/main/Main.class", b"unchanged-main-class-payload"),
        ("hs/main/Main.link.json", pruner._canonical(main).encode()),
        ("NATIVE/native.json", b"unchanged-native-payload"),
        ("META-INF/ghcjvm/licenses/README.md", b"license payload"),
    ]
    if include_flush:
        runtime = manifest(
            "GHC.Internal.TopHandler", "hs/main/GHC/Internal/TopHandler",
            [flush],
        )
        runtime["rts_abi"] = abi
        entries[3:3] = [
            ("hs/main/GHC/Internal/TopHandler.class", b"unchanged-flush-class-payload"),
            ("hs/main/GHC/Internal/TopHandler.link.json", pruner._canonical(runtime).encode()),
        ]
    return entries


def write_jar(path: Path, entries: list[tuple[str, bytes]]) -> None:
    with zipfile.ZipFile(path, "w", compression=zipfile.ZIP_DEFLATED) as jar:
        for name, payload in entries:
            jar.writestr(name, payload)


def read_entries(path: Path) -> dict[str, bytes]:
    with zipfile.ZipFile(path) as jar:
        return {name: jar.read(name) for name in jar.namelist()}


class ExecutableMetadataPruning(unittest.TestCase):
    def setUp(self) -> None:
        self.temp = tempfile.TemporaryDirectory(prefix="ghcjvm-metadata-prune-")
        self.root = Path(self.temp.name)
        self.source = self.root / "program.jar"
        self.output = self.root / "pruned.jar"

    def tearDown(self) -> None:
        self.temp.cleanup()

    def prune(self) -> dict[str, int | str]:
        digest = hashlib.sha256(self.source.read_bytes()).hexdigest()
        return pruner.prune_program_jar(
            self.source, self.output, validated_sha256=digest
        )

    def test_filters_only_live_binding_lists_and_preserves_other_payloads(self) -> None:
        write_jar(self.source, sample_entries())
        result = self.prune()
        before, after = read_entries(self.source), read_entries(self.output)
        self.assertEqual(list(before), list(after))
        for name in before:
            if not name.endswith(".link.json"):
                self.assertEqual(after[name], before[name], name)
        main_before = json.loads(before["hs/main/Main.link.json"])
        main_after = json.loads(after["hs/main/Main.link.json"])
        self.assertEqual(set(main_before) - {"bindings", "static_defs"},
                         set(main_after) - {"bindings", "static_defs"})
        self.assertEqual(main_before["imports"], main_after["imports"])
        self.assertEqual(main_before["statics"], main_after["statics"])
        self.assertEqual(main_before["constructors"], main_after["constructors"])
        kept = {pruner._identity_key(binding["id"], "test")
                for binding in main_after["bindings"]}
        self.assertEqual(kept, {
            pruner._identity_key(ident(":Main", "main"), "test"),
            pruner._identity_key(ident("Main", "leaf"), "test"),
            pruner._identity_key(ident("Main", "static"), "test"),
        })
        self.assertEqual(len(main_after["static_defs"]), 1)
        self.assertEqual(result["original_bindings"], 5)
        self.assertEqual(result["kept_bindings"], 4)

    def test_refuses_malformed_unreachable_binding_instead_of_hiding_it(self) -> None:
        write_jar(self.source, sample_entries(malformed_unreachable=True))
        with self.assertRaisesRegex(pruner.PruneError, "identity"):
            self.prune()
        self.assertFalse(self.output.exists())

    def test_refuses_duplicate_unreachable_binding_identity(self) -> None:
        write_jar(self.source, sample_entries(duplicate_unreachable=True))
        with self.assertRaisesRegex(pruner.PruneError, "duplicate binding"):
            self.prune()
        self.assertFalse(self.output.exists())

    def test_preserves_manifest_abi_bytes_for_rts_prevalidation(self) -> None:
        write_jar(self.source, sample_entries(abi="wrong-rts-abi"))
        # Production Linker validation is supplied by the assembler pipeline;
        # this test checks that the transform never edits ABI metadata.
        before = read_entries(self.source)
        result = self.prune()
        after = read_entries(self.output)
        self.assertEqual(json.loads(after["hs/main/Main.link.json"])["rts_abi"], "wrong-rts-abi")
        self.assertEqual(result["modules"], 2)
        self.assertEqual(before["hs/main/Main.class"], after["hs/main/Main.class"])

    def test_refuses_library_archive_without_fixed_entry(self) -> None:
        write_jar(self.source, [(name, payload) for name, payload in sample_entries()
                                if name != pruner.ENTRY_PATH])
        with self.assertRaisesRegex(pruner.PruneError, "no compiler-recorded entry"):
            self.prune()

    def test_entry_and_static_dependency_cycle_terminate(self) -> None:
        write_jar(self.source, sample_entries(static_cycle=True))
        result = self.prune()
        after = read_entries(self.output)
        main = json.loads(after["hs/main/Main.link.json"])
        kept = {binding["id"]["name"] for binding in main["bindings"]}
        self.assertIn("static", kept)
        self.assertIn("static2", kept)
        self.assertEqual(result["kept_static_defs"], 2)

    def test_entry_root_is_sufficient_when_optional_flush_binding_is_absent(self) -> None:
        write_jar(self.source, sample_entries(include_flush=False))
        result = self.prune()
        self.assertEqual(result["modules"], 1)
        self.assertEqual(result["kept_bindings"], 3)

    def test_caf_entry_root_keeps_its_referenced_dependencies(self) -> None:
        write_jar(self.source, sample_entries(caf_root=True))
        self.prune()
        main = json.loads(read_entries(self.output)["hs/main/Main.link.json"])
        kept = {binding["id"]["name"] for binding in main["bindings"]}
        self.assertIn("main", kept)
        self.assertIn("leaf", kept)
        self.assertIn("static", kept)

    def test_unreachable_opaque_static_definitions_are_not_reinterpreted(self) -> None:
        entries = sample_entries(include_flush=False)
        opaque = manifest("Unused", "hs/main/Unused", [
            {"id": ident("Unused", "dead"), "kind": "function", "refs": []}
        ])
        opaque["static_defs"] = {"unreachable": "opaque"}
        entries.extend([
            ("hs/main/Unused.class", b"unused class"),
            ("hs/main/Unused.link.json", pruner._canonical(opaque).encode()),
        ])
        write_jar(self.source, entries)
        self.prune()
        output = read_entries(self.output)
        self.assertEqual(
            json.loads(output["hs/main/Unused.link.json"])["static_defs"],
            {"unreachable": "opaque"},
        )

    def test_invalid_unreachable_static_definition_ids_are_preserved(self) -> None:
        entries = sample_entries(include_flush=False)
        doc = json.loads(dict(entries)["hs/main/Main.link.json"])
        doc["static_defs"].extend([
            {"id": {}, "unreachable": "empty-object"},
            {"id": [], "unreachable": "array"},
        ])
        entries = [(name, pruner._canonical(doc).encode() if name.endswith("Main.link.json") else data)
                   for name, data in entries]
        write_jar(self.source, entries)
        self.prune()
        output_doc = json.loads(read_entries(self.output)["hs/main/Main.link.json"])
        invalid = [item for item in output_doc["static_defs"]
                   if isinstance(item, dict) and item.get("unreachable")]
        self.assertEqual(invalid, [
            {"id": {}, "unreachable": "empty-object"},
            {"id": [], "unreachable": "array"},
        ])

    def test_static_addr_argument_keeps_addr_binding_without_refs(self) -> None:
        entries = sample_entries(include_flush=False)
        addr_id = ident("Main", "address")
        rewritten = []
        for name, payload in entries:
            if name == "hs/main/Main.link.json":
                doc = json.loads(payload)
                doc["static_defs"][0]["args"] = [{"static": addr_id, "kind": "addr"}]
                doc["bindings"].append({"id": addr_id, "kind": "addr", "bytes": "0102"})
                payload = pruner._canonical(doc).encode()
            rewritten.append((name, payload))
        write_jar(self.source, rewritten)
        self.prune()
        output = json.loads(read_entries(self.output)["hs/main/Main.link.json"])
        names = {binding["id"]["name"] for binding in output["bindings"]}
        self.assertIn("address", names)

    def test_static_addr_with_refs_keeps_its_dependencies(self) -> None:
        entries = sample_entries(include_flush=False)
        addr_id = ident("Main", "address")
        dependency_id = ident("Main", "addressDependency")
        rewritten = []
        for name, payload in entries:
            if name == "hs/main/Main.link.json":
                doc = json.loads(payload)
                doc["static_defs"][0]["args"] = [{"static": addr_id, "kind": "addr"}]
                doc["bindings"].append({"id": addr_id, "kind": "addr", "bytes": "0102",
                                        "refs": [dependency_id]})
                doc["bindings"].append({"id": dependency_id, "kind": "function", "refs": []})
                payload = pruner._canonical(doc).encode()
            rewritten.append((name, payload))
        write_jar(self.source, rewritten)
        self.prune()
        output = json.loads(read_entries(self.output)["hs/main/Main.link.json"])
        names = {binding["id"]["name"] for binding in output["bindings"]}
        self.assertIn("address", names)
        self.assertIn("addressDependency", names)

    def test_optional_flush_root_matches_linker_identity_rules(self) -> None:
        alternate = {
            "entity": "binding", "unit": "alternate-unit",
            "module": "GHC.Internal.TopHandler", "name": "flushStdHandles", "ns": "x",
        }
        write_jar(self.source, sample_entries(flush_identity=alternate))
        self.prune()
        runtime = json.loads(read_entries(self.output)["hs/main/GHC/Internal/TopHandler.link.json"])
        self.assertEqual(len(runtime["bindings"]), 1)

        numbered = dict(alternate, ord=3)
        write_jar(self.source, sample_entries(flush_identity=numbered))
        self.prune()
        runtime = json.loads(read_entries(self.output)["hs/main/GHC/Internal/TopHandler.link.json"])
        self.assertEqual(runtime["bindings"], [])

    def test_ambiguous_optional_flush_root_is_refused(self) -> None:
        entries = sample_entries()
        alternate = {
            "entity": "binding", "unit": "other", "module": "GHC.Internal.TopHandler",
            "name": "flushStdHandles", "ns": "x",
        }
        runtime = manifest("GHC.Internal.TopHandler", "hs/main/GHC/Internal/TopHandler", [
            {"id": {
                "entity": "binding", "unit": "ghc-internal",
                "module": "GHC.Internal.TopHandler", "name": "flushStdHandles", "ns": "v",
            }, "kind": "function", "refs": []},
            {"id": alternate, "kind": "function", "refs": []},
        ])
        rewritten = [(name, pruner._canonical(runtime).encode()
                      if name.endswith("TopHandler.link.json") else payload)
                     for name, payload in entries]
        write_jar(self.source, rewritten)
        with self.assertRaisesRegex(pruner.PruneError, "ambiguous"):
            self.prune()

    def test_snapshot_hash_and_zip_parse_use_one_immutable_read(self) -> None:
        write_jar(self.source, sample_entries())
        original = self.source.read_bytes()
        real_read_bytes = Path.read_bytes
        digest = hashlib.sha256(original).hexdigest()

        def read_then_mutate(path: Path) -> bytes:
            result = real_read_bytes(path)
            if path == self.source:
                self.source.write_bytes(b"mutated after snapshot")
            return result

        with mock.patch.object(Path, "read_bytes", read_then_mutate):
            result = pruner.prune_program_jar(
                self.source, self.output, validated_sha256=digest
            )
        self.assertEqual(result["program_sha256"], hashlib.sha256(original).hexdigest())
        with zipfile.ZipFile(io.BytesIO(original)) as before, zipfile.ZipFile(self.output) as after:
            self.assertEqual(before.comment, after.comment)
            self.assertEqual(before.namelist(), after.namelist())

    def test_refuses_duplicate_zip_entries(self) -> None:
        with zipfile.ZipFile(self.source, "w", compression=zipfile.ZIP_DEFLATED) as jar:
            jar.writestr(ENTRY_PATH := pruner.ENTRY_PATH,
                         pruner._canonical(ENTRY).encode())
            jar.writestr(ENTRY_PATH, pruner._canonical(ENTRY).encode())
        with self.assertRaisesRegex(pruner.PruneError, "duplicate ZIP entry"):
            self.prune()

    def test_cli_binds_transform_to_linker_validated_original_bytes(self) -> None:
        write_jar(self.source, sample_entries())
        proc = subprocess.run(
            [sys.executable, "-B", str(SCRIPT), "--program", str(self.source),
             "--out", str(self.output), "--validated-sha256", "0" * 64],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, check=False,
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn(b"changed after production Linker validation", proc.stderr)
        self.assertFalse(self.output.exists())
        digest = hashlib.sha256(self.source.read_bytes()).hexdigest()
        proc = subprocess.run(
            [sys.executable, "-B", str(SCRIPT), "--program", str(self.source),
             "--out", str(self.output), "--validated-sha256", digest],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, check=False,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        self.assertTrue(self.output.is_file())


def _zip_payloads(path: Path) -> tuple[list[str], dict[str, bytes]]:
    with zipfile.ZipFile(path, "r") as jar:
        names = jar.namelist()
        return names, {name: jar.read(name) for name in names}


class InstalledExecutableMetadataPruning(unittest.TestCase):
    """Opt-in real source -> installed executable -> sandboxed JAR run.

    Set GHC_JVM_PRUNE_INSTALL_HOME to an already prepared install. This test
    never installs or mutates it. The explicit GHC_JVM_HOME in the sanitized
    child env makes the wrapper load only that install's driver; both driver
    and prune helper must exist beside each other in its libexec tree.
    """

    maxDiff = 4096

    def _prepared_install(self) -> tuple[Path, Path, Path]:
        raw_home = os.environ.get("GHC_JVM_PRUNE_INSTALL_HOME")
        if not raw_home:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_PRUNE_INSTALL_HOME to an already prepared install"
            )
        home = Path(raw_home).resolve()
        cmd = home / "bin" / "jvm-unknown-java25-ghc"
        libexec = home / "libexec" / "ghc-jvm"
        installed_driver = libexec / "ghc_jvm.py"
        installed_helper = libexec / "prune_executable_metadata.py"
        self.assertTrue(cmd.is_file(), f"missing installed command: {cmd}")
        self.assertTrue(installed_driver.is_file(), f"missing installed driver: {installed_driver}")
        self.assertTrue(installed_helper.is_file(), f"missing installed pruning helper: {installed_helper}")
        self.assertEqual(installed_driver.resolve().parent, libexec.resolve())
        self.assertEqual(installed_helper.resolve().parent, libexec.resolve())
        self.assertEqual(
            hashlib.sha256(installed_driver.read_bytes()).digest(),
            hashlib.sha256((ROOT / "scripts" / "ghc_jvm.py").read_bytes()).digest(),
            "prepared install driver is stale relative to this source tree",
        )
        self.assertEqual(
            hashlib.sha256(installed_helper.read_bytes()).digest(),
            hashlib.sha256(SCRIPT.read_bytes()).digest(),
            "prepared install pruning helper is stale relative to this source tree",
        )
        return home, cmd, installed_helper

    def test_installed_full_and_pruned_executables_match_and_preserve_assets(self) -> None:
        home, cmd, _helper = self._prepared_install()
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "metadata-prune-src-")
        tmp = demo.fresh_work(self, "metadata-prune-tmp-")
        owned_home = demo.fresh_work(self, "metadata-prune-home-")
        demo.install_fixture(self, demo.FIXTURES / "hello" / "Main.hs",
                             work / "Main.hs", demo.HELLO_SRC)
        env = demo.clean_env(tmpdir=tmp, homedir=owned_home)
        # This explicit selector forbids the wrapper's checkout convenience path.
        env["GHC_JVM_HOME"] = str(home)

        full = work / "full.jar"
        full_build = demo.run_child(
            self, logdir, "compile-full", [str(cmd), "Main.hs", "-o", str(full)],
            work, demo.COMPILE_TIMEOUT, env,
        )
        demo.retain_build(logdir, "compile-full", work / "Main.hs", full)
        self.assertEqual(full_build.returncode, 0,
                         f"full-export compile rc={full_build.returncode}\nlog: {logdir}")
        self.assertTrue(full.is_file(), f"full-export JAR missing\nlog: {logdir}")

        pruned = work / "pruned.jar"
        pruned_build = demo.run_child(
            self, logdir, "compile-pruned",
            [str(cmd), "--prune-metadata", "Main.hs", "-o", str(pruned)],
            work, demo.COMPILE_TIMEOUT, env,
        )
        demo.retain_build(logdir, "compile-pruned", work / "Main.hs", pruned)
        self.assertEqual(pruned_build.returncode, 0,
                         f"pruned compile rc={pruned_build.returncode}\nlog: {logdir}")
        self.assertTrue(pruned.is_file(), f"pruned JAR missing\nlog: {logdir}")

        full_names, full_entries = _zip_payloads(full)
        pruned_names, pruned_entries = _zip_payloads(pruned)
        self.assertEqual(full_names, pruned_names, "pruning changed ZIP entry names/order")
        self.assertEqual(len(full_names), len(set(full_names)), "full JAR has duplicate ZIP names")
        self.assertEqual(len(pruned_names), len(set(pruned_names)), "pruned JAR has duplicate ZIP names")
        self.assertEqual(
            full_entries[pruner.ENTRY_PATH], pruned_entries[pruner.ENTRY_PATH],
            "compiler-recorded entry/runMainIO root changed",
        )
        nonmetadata = [name for name in full_names if not name.endswith(".link.json")]
        self.assertTrue(nonmetadata)
        for name in nonmetadata:
            self.assertEqual(full_entries[name], pruned_entries[name], name)
        native_names = [name for name in full_names
                        if name.startswith("NATIVE/") or name == "META-INF/ghcjvm/native.json"]
        license_names = [name for name in full_names if name.startswith("META-INF/ghcjvm/licenses/")]
        self.assertTrue(native_names, "assembled executable omitted native payloads")
        self.assertTrue(license_names, "assembled executable omitted dependency licenses")
        for name in native_names + license_names:
            self.assertEqual(full_entries[name], pruned_entries[name], name)

        full_binding_count = 0
        pruned_binding_count = 0
        full_flush = set()
        pruned_flush = set()
        for name in full_names:
            if not name.endswith(".link.json"):
                continue
            full_doc = json.loads(full_entries[name])
            pruned_doc = json.loads(pruned_entries[name])
            self.assertEqual(set(full_doc) - {"bindings", "static_defs"},
                             set(pruned_doc) - {"bindings", "static_defs"}, name)
            for key in set(full_doc) - {"bindings", "static_defs"}:
                self.assertEqual(full_doc[key], pruned_doc[key], f"{name}:{key}")
            full_binding_count += len(full_doc["bindings"])
            pruned_binding_count += len(pruned_doc["bindings"])
            for doc, target in ((full_doc, full_flush), (pruned_doc, pruned_flush)):
                target.update(
                    pruner._identity_key(binding["id"], name)
                    for binding in doc["bindings"]
                    if binding.get("id", {}).get("module") == "GHC.Internal.TopHandler"
                    and binding.get("id", {}).get("name") == "flushStdHandles"
                    and "ord" not in binding.get("id", {})
                )
        self.assertGreater(full_binding_count, pruned_binding_count,
                           "opt-in pruning did not reduce exported link bindings")
        self.assertTrue(full_flush, "unpruned executable has no canonical optional flush root")
        self.assertEqual(full_flush, pruned_flush, "optional flush root was pruned")

        java_record = (home / "libexec" / "ghc-jvm" / "jdk-home.txt").read_text(encoding="utf-8").strip()
        java = str(Path(java_record) / "bin" / "java")
        runs = []
        for name, artifact in (("run-full", full), ("run-pruned", pruned)):
            run_dir = demo.fresh_work(self, f"metadata-prune-{name}-")
            shutil.copy2(artifact, run_dir / "Hello.jar")
            run = demo.run_child(
                self, logdir, name, [java, "-jar", "Hello.jar"], run_dir,
                demo.RUN_TIMEOUT, demo.clean_env(tmpdir=tmp, homedir=owned_home),
            )
            self.assertEqual(run.returncode, 0, f"{name} rc={run.returncode}\nlog: {logdir}")
            self.assertEqual(run.stdout, demo.HELLO_OUT, f"{name} stdout={run.stdout!r}\nlog: {logdir}")
            self.assertEqual(len(run.stdout), 11)
            self.assertEqual(run.stderr, b"", f"{name} stderr={run.stderr!r}\nlog: {logdir}")
            runs.append((run.returncode, run.stdout, run.stderr))
        self.assertEqual(runs[0], runs[1], "pruned and full executable outcomes differ")

    def test_prune_hook_refusal_and_helper_failure_preserve_existing_output(self) -> None:
        """The existing driver hook never publishes after either failed step."""
        with tempfile.TemporaryDirectory(prefix="ghcjvm-prune-hook-") as raw:
            root = Path(raw)
            assembled = root / "original.jar"
            assembled.write_bytes(b"unpruned-original")
            out = root / "already-good.jar"
            original_output = b"previous successful artifact"
            out.write_bytes(original_output)
            tools = {
                "compiler_jar": root / "compiler.jar",
                "rts_jar": root / "rts.jar",
                "bcprov_jar": root / "bcprov.jar",
                "validator_home": root,
            }
            refused = subprocess.CompletedProcess([], 3, "", "canonical Linker refusal\n")
            with mock.patch.object(driver, "executable_step", return_value=refused) as step:
                rc = driver.prune_validated_build(tools, assembled, out, "/pinned/java", 2)
            self.assertEqual(rc, 5)
            self.assertEqual(out.read_bytes(), original_output)
            self.assertEqual(step.call_count, 1)
            validate_argv = step.call_args.args[1]
            self.assertIn("ghcjvm.rts.PrePruneValidate", validate_argv)
            self.assertIn(str(assembled), validate_argv)

            attestation = json.dumps({
                "validated": True, "jar": str(assembled),
                "sha256": hashlib.sha256(assembled.read_bytes()).hexdigest(),
            }) + "\n"
            steps = [
                subprocess.CompletedProcess([], 0, attestation, ""),
                subprocess.CompletedProcess([], 5, "", "pruner refusal\n"),
            ]
            with mock.patch.object(driver, "executable_step", side_effect=steps) as step:
                rc = driver.prune_validated_build(tools, assembled, out, "/pinned/java", 2)
            self.assertEqual(rc, 5)
            self.assertEqual(out.read_bytes(), original_output)
            self.assertEqual(step.call_count, 2)
            prune_argv = step.call_args.args[1]
            self.assertIn("--program", prune_argv)
            self.assertIn(str(assembled), prune_argv)
            self.assertEqual(list(root.glob("already-good.jar.prune-*")), [])


if __name__ == "__main__":
    unittest.main()
