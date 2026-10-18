#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Fresh original upstream NonNativeSwitch with exact per-test -O2.

Pure source/argv controls only (no children/writes):
  python3 -B tests/e2e/test_native_cli_opt_level.py PureOptLevel -v
Actual selector, ONLY inside an admitted complete-tree resource controller:
  GHC_JVM_NATIVE_CLI_O2=1 GHC_JVM_NATIVE_PLAN_LEASED=1 \
    GHC_JVM_DEMO_CMD=/ABS/PREFIX/bin/jvm-unknown-java25-ghc \
    GHC_JVM_TEST_COMPILER_PROFILE=/ABS/owned/compiler.sb \
    python3 -B tests/e2e/test_native_cli_opt_level.py NativeCliOptLevel.test_non_native_switch -v

The exact pinned all.T action is compile_and_run, normal, ['-O2']; no stdin,
companions or source/golden rewrites. Native GHC first defines an independent
observation and must match the protected 47-byte stdout. The actual installed
native source pipeline then produces a new JAR, copied alone and launched twice.
Entry/runMainIO evidence uses actual compiler-recorded link refs; ordinary JARs
need not bundle a JSTG document. This is reference reachability, not AST proof.
No manual plan selector, worker-selection claim, native Cmm bug qualification,
performance or broad O2 compatibility claim follows from this one case.

The trusted controller stays outside compiler SB; native GHC and installed CLI
receive the bound compiler profile exactly once. Guests use the established
native/JDK sandbox helpers. Root must bind every resource/tool/profile/owned
path and admit the existing CPU60/tree4GiB/process24/log32MiB/nooutput120 caps;
markers/profile existence are prerequisites, not admission proof. Native RTS384M
and JVM1G/four-core flags remain the established guest bounds. All actual
compilation/native/JVM execution is UNRUN until leased.
"""
from __future__ import annotations

import copy
import hashlib
import importlib.util
import json
import os
from pathlib import Path
import shutil
from types import SimpleNamespace
import sys
import unittest
from unittest import mock
import uuid
import zipfile

ROOT = Path(__file__).resolve().parents[2]


def _load(name, path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


tree = _load("tree_helpers_for_cli_opt_level", ROOT / "tests/e2e/test_native_int_case_tree_pipeline.py")
canonical = _load("canonical_for_cli_opt_level", ROOT / "jstg2/canonical.py")
OWNER = "hs/main/Main"
LINK_PATH = OWNER + ".link.json"
RTS_ABI = "ghc-jvm-rts-0.4-draft"
shared = tree.shared
demo, plan_mvp, sandbox = shared.demo, shared.plan_mvp, shared.jvm_sandbox
UPSTREAM = Path("/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source")
CASE_DIR = UPSTREAM / "testsuite/tests/primops/should_run"
CASE = "NonNativeSwitch"
FIXTURE, GOLDEN, DECLARATIONS = CASE_DIR / (CASE + ".hs"), CASE_DIR / (CASE + ".stdout"), CASE_DIR / "all.T"
SOURCE_SHA = "509f2dafac2ca010aeb7cc61ab38a4b32e8429fc9b912a5ce81ce3ac567f0a03"
GOLDEN_SHA = "73e484792cd59913f3a7f87c7165efa3cfddfbde18dc949b38c0ebe6e1e385c2"
ALL_T_SHA = "fa26783a2e968ff3aaae431f99b5de9f9865863260ccb62461244526adccecac"
DECLARATION = "test('NonNativeSwitch', normal, compile_and_run, ['-O2'])"
ENABLED = "GHC_JVM_NATIVE_CLI_O2"
PROFILE_ENV = "GHC_JVM_TEST_COMPILER_PROFILE"
COMPILE_TIMEOUT = 300


def _sha(data):
    return hashlib.sha256(data).hexdigest()


def _progress(message):
    print("[native-cli-opt-level] " + message, flush=True)


def _compile_argv(cli, jar):
    return [str(cli), "+RTS", "-M384m", "-RTS", "-O2", FIXTURE.name, "-o", str(jar)]


def _native_argv(binary):
    return [str(shared.PINNED_GHC), "+RTS", "-M384m", "-RTS", "-O2", "-rtsopts",
            FIXTURE.name, "-o", str(binary)]


def _compiler_child(profile, command):
    # The outer trusted controller stays outside SB; upstream compiler stages
    # inherit this one sandbox. This function builds argv, not another runner.
    return [sandbox.SANDBOX_EXEC, "-f", str(profile), *command]


def _compiled(test, result, jar):
    test.assertEqual(result.returncode, 0, "fresh installed compilation failed")
    test.assertEqual(result.stdout, f"Compiling {FIXTURE.name}\nLinking {Path(jar).name}\n".encode())
    test.assertEqual(result.stderr, b"", "unexpected compiler diagnostics")


def _identity_key(test, identity):
    # Exact global identities from link refs: no name/ordinal/parent erasure.
    test.assertIsInstance(identity, dict)
    required = {"entity", "unit", "module", "name", "ns"}
    test.assertTrue(required <= set(identity) <= required | {"ord", "parent"})
    test.assertIn(identity["entity"], ("binding", "constructor"))
    for field in ("unit", "module", "name"):
        test.assertIsInstance(identity[field], str)
        test.assertTrue(identity[field])
    test.assertIn(identity["ns"], ("v", "d", "t", "tv", "f"))
    test.assertEqual("parent" in identity, identity["ns"] == "f")
    if "parent" in identity:
        test.assertIsInstance(identity["parent"], str)  # empty field parent is valid
    if "ord" in identity:
        test.assertIs(type(identity["ord"]), int)
        test.assertTrue(0 <= identity["ord"] <= 2147483647)
    if identity["entity"] == "constructor":
        test.assertEqual(identity["ns"], "d")
    return canonical.render(identity)


def _entry_evidence(test, archive):
    # This fixed fixture's Main/main writer path follows Codegen.classNameOf
    # and Main's class+'.link.json' rule, not a guessed worker/method label.
    names = archive.namelist()
    for path in (tree.ENTRY_PATH, LINK_PATH, OWNER + ".class", "META-INF/MANIFEST.MF", "ghcjvm/rts/JarMain.class"):
        test.assertEqual(names.count(path), 1, "missing/duplicate " + path)
    entry_bytes, link_bytes = archive.read(tree.ENTRY_PATH), archive.read(LINK_PATH)
    test.assertLessEqual(len(link_bytes), 1048576)
    test.assertTrue(shared._same_typed_json(tree._json(entry_bytes), tree.EXPECTED_ENTRY))
    link = tree._json(link_bytes)
    test.assertIsInstance(link, dict)
    for field, expected in (("format", "ghc-jvm-link"), ("version", 2), ("unit", "main"),
                            ("module", "Main"), ("class", OWNER), ("rts_abi", RTS_ABI)):
        test.assertTrue(shared._same_typed_json(link.get(field), expected), "link " + field + " differs")
    rows = link.get("bindings")
    test.assertIsInstance(rows, list)
    test.assertLessEqual(len(rows), 65537)
    by_id = {}
    for row in rows:
        test.assertIsInstance(row, dict)
        identity = row.get("id")
        key = _identity_key(test, identity)
        test.assertEqual(identity["entity"], "binding")
        test.assertEqual(identity["unit"], "main")
        test.assertTrue(identity["module"] == "Main" or shared._same_typed_json(identity, tree.ENTRY_ID))
        test.assertNotIn(key, by_id, "ambiguous full link identity")
        test.assertIsInstance(row.get("refs"), list)
        by_id[key] = row
    root_key = _identity_key(test, tree.ENTRY_ID)
    test.assertIn(root_key, by_id, "compiler-recorded entry has no exact link binding")
    root = by_id[root_key]
    test.assertIn(root.get("kind"), ("function", "caf"))
    test.assertIs(type(root.get("label")), int)
    test.assertTrue(0 <= root["label"] <= 2147483647)
    imports = link.get("imports")
    test.assertIsInstance(imports, list)
    targets = [{"entity": "binding", "unit": "ghc-internal", "module": "GHC.Internal.TopHandler",
                "name": name, "ns": "v"} for name in ("runMainIO", "runMainIO1")]
    pending, visited, found = [root_key], set(), []
    while pending:
        key = pending.pop()
        if key in visited:
            continue
        visited.add(key)
        row = by_id[key]
        test.assertNotEqual(row.get("kind"), "refused", "refused reachable binding")
        for reference in row["refs"]:
            ref_key = _identity_key(test, reference)
            if any(shared._same_typed_json(reference, target) for target in targets):
                matches = [item for item in imports if isinstance(item, dict)
                           and shared._same_typed_json(item.get("id"), reference)]
                test.assertEqual(len(matches), 1, "missing/ambiguous reachable runMainIO import")
                found.append(reference)
            if ref_key in by_id:
                pending.append(ref_key)
            elif reference["entity"] == "binding" and reference["unit"] == "main" and reference["module"] in ("Main", ":Main"):
                test.fail("dangling reachable full link identity")
    test.assertTrue(found, "entry has no compiler-recorded reachable TopHandler.runMainIO/1 reference")
    manifest = archive.read("META-INF/MANIFEST.MF")
    lines = manifest.split(b"\r\n")
    main_fields = [i for i, line in enumerate(lines) if line.startswith(b"Main-Class:")]
    test.assertEqual(len(main_fields), 1)
    position = main_fields[0]
    test.assertEqual(lines[position], b"Main-Class: ghcjvm.rts.JarMain")
    test.assertFalse(position + 1 < len(lines) and lines[position + 1].startswith(b" "))
    return {"entry_sha256": _sha(entry_bytes), "link_sha256": _sha(link_bytes),
            "class_entry": OWNER + ".class", "class_sha256": _sha(archive.read(OWNER + ".class")),
            "manifest_sha256": _sha(manifest), "launcher_class_sha256": _sha(archive.read("ghcjvm/rts/JarMain.class")),
            "root_identity": tree.ENTRY_ID, "root_label": root["label"], "reachable_runMainIO": found,
            "claim": "compiler-recorded full-identity reference reachability, not JSTG AST proof"}


def _setup(test):
    if os.environ.get(ENABLED) != "1":
        test.skipTest(f"NOT ACCEPTANCE: {ENABLED}=1 and actual outer admission required")
    chosen = plan_mvp.need_leased(test)
    explicit = os.environ.get("GHC_JVM_DEMO_CMD", "")
    test.assertTrue(explicit and Path(explicit).is_absolute(), "select an absolute installed native CLI")
    cli = Path(explicit).resolve(strict=True)
    test.assertEqual(cli, Path(chosen).resolve(strict=True))
    test.assertEqual((cli.parent.name, cli.name), ("bin", "jvm-unknown-java25-ghc"))
    test.assertTrue(os.access(cli, os.X_OK))
    with cli.open("rb") as stream:
        test.assertIn(stream.read(4), (b"\xcf\xfa\xed\xfe", b"\xfe\xed\xfa\xcf", b"\x7fELF"))
    profile_text = os.environ.get(PROFILE_ENV, "")
    test.assertTrue(profile_text and Path(profile_text).is_absolute(), "caller-bound compiler profile required")
    profile = Path(profile_text).resolve(strict=True)
    test.assertTrue(profile.is_file())
    prefix = cli.parent.parent
    lib = prefix / "libexec/ghc-jvm"
    paths = {"cli": cli, "compiler_profile": profile, "fixture": FIXTURE, "golden": GOLDEN, "all_T": DECLARATIONS,
             "boot_index": prefix / "share/ghc-jvm/bootlib.index.json",
             "schema": lib / "schemas/jstg-v2.schema.json", "jdk_record": lib / "jdk-home.txt",
             "frontend_tools": lib / "frontend-tools-path.txt", "frontend": lib / "frontend/bin/ghc-jvm-frontend",
             "compiler_jar": lib / "jvm/ghc-jvm-compiler.jar", "rts_jar": lib / "jvm/ghc-jvm-rts.jar",
             "provider": lib / "deps/bcprov-jdk18on-1.83.jar", "native_manifest": lib / "native/native.json"}
    for name, record in (("supervisor", "supervisor-path.txt"), ("sha256sum", "sha256sum-path.txt")):
        value = (lib / record).read_text(encoding="utf-8").strip()
        test.assertTrue(value and Path(value).is_absolute() and not any(c in value for c in "\0\r\n"))
        test.assertTrue(Path(value).is_file() and os.access(value, os.X_OK))
        paths[name], paths[name + "_record"] = Path(value), lib / record
    home = paths["jdk_record"].read_text(encoding="utf-8").strip()
    test.assertTrue(home and Path(home).is_absolute() and not any(c in home for c in "\0\r\n"))
    jdk = Path(home).resolve(strict=True)
    test.assertRegex((jdk / "release").read_text(), r'(?m)^JAVA_VERSION="25(?:\.|\")')
    test.assertTrue((jdk / "bin/java").is_file() and os.access(jdk / "bin/java", os.X_OK))
    paths.update(java=jdk / "bin/java", jdk_release=jdk / "release", native_ghc=shared.PINNED_GHC,
                 sandbox_exec=Path(sandbox.SANDBOX_EXEC), cpu_shell=Path("/bin/sh"), sleep=Path("/bin/sleep"),
                 test=Path(__file__), tree_helper=Path(tree.__file__), shared_helper=Path(shared.__file__),
                 demo_helper=Path(demo.__file__), lease_helper=Path(plan_mvp.__file__),
                 sandbox_helper=ROOT / "scripts/jvm_sandbox.py", procgroup_helper=ROOT / "scripts/procgroup.py",
                 env_helper=ROOT / "scripts/agent_env.py", canonical_helper=ROOT / "jstg2/canonical.py")
    test.assertEqual(shared._file_binding(shared.PINNED_GHC)["sha256"], shared.PINNED_GHC_SHA256)
    for name in ("otool", "pgrep", "bash"):
        tool = shutil.which(name)
        test.assertIsNotNone(tool, f"existing helper tool unavailable: {name}")
        paths[name] = Path(tool)
    return cli, prefix, jdk, profile, paths


def _clean(test, tmp, before):
    test.assertEqual(demo.without_jvm_admin(demo.snapshot_tree(tmp) - before), [], "owned scratch leaked")


def _run(test):
    source = FIXTURE.read_bytes()
    expected = GOLDEN.read_bytes()
    test.assertEqual(_sha(source), SOURCE_SHA)
    test.assertEqual(_sha(expected), GOLDEN_SHA)
    test.assertEqual(_sha(DECLARATIONS.read_bytes()), ALL_T_SHA)
    test.assertIn(DECLARATION, DECLARATIONS.read_text().splitlines())
    cli, prefix, jdk, profile, paths = _setup(test)
    log = demo.case_log(test)
    native_work = demo.fresh_work(test, "opt-level-native-")
    work = demo.fresh_work(test, "opt-level-cli-")
    tmp, home = demo.fresh_work(test, "opt-level-tmp-"), demo.fresh_work(test, "opt-level-home-")
    env = demo.clean_env(tmpdir=tmp, homedir=home)
    test.assertNotIn("GHCRTS", env)
    for directory in (native_work, work):
        (directory / FIXTURE.name).write_bytes(source)
        test.assertEqual((directory / FIXTURE.name).read_bytes(), source)
    paths.update(native_source=native_work / FIXTURE.name, cli_source=work / FIXTURE.name)
    (log / FIXTURE.name).write_bytes(source)
    (log / GOLDEN.name).write_bytes(expected)
    bindings = {name: shared._file_binding(path) for name, path in paths.items()}
    commands = {}
    record = {"route": "auto", "selected_sources": 1, "case": CASE,
              "original_action": "compile_and_run", "original_options": "-O2", "way": "normal",
              "files": bindings, "commands": commands,
              "scope": "original source behavior; no native-plan selection or Cmm/backend bug claim",
              "lease_marker": os.environ.get(plan_mvp.LEASE_VAR), "status": "in progress"}
    def save():
        (log / "opt-level-inputs.json").write_text(json.dumps(record, sort_keys=True, indent=2) + "\n")
    save()
    binary = native_work / "non-native-switch-native"
    commands["native_build"] = _compiler_child(profile, _native_argv(binary))
    save()
    _progress("native-build: starting compiler child")
    built = demo.run_child(test, log, "native-build", shared._limited(commands["native_build"]), native_work, COMPILE_TIMEOUT, env)
    _progress("native-build: compiler child returned")
    demo.retain_build(log, "native", native_work / FIXTURE.name, binary)
    test.assertEqual(built.returncode, 0)
    bindings["native_binary"] = shared._file_binding(binary)
    commands["native_run"] = [str(binary), "+RTS", "-M384m", "-RTS"]
    save()
    _progress("native-oracle: starting guest")
    native = sandbox.launch(commands["native_run"], readable=sandbox.native_inputs(binary), jdk=None,
        timeout=float(demo.RUN_TIMEOUT), cpu_seconds=60, env_extra={"HOME": str(home)})
    _progress("native-oracle: guest returned")
    demo.write_run_log(log, "native-run", argv=commands["native_run"], cwd=native_work,
        returncode=native.status, stdout=native.stdout, stderr=native.stderr)
    test.assertIsNone(native.ended)
    test.assertEqual((native.status, native.stdout, native.stderr), (0, expected, b""))
    jar = work / "program.jar"
    commands["installed_build"] = _compiler_child(profile, _compile_argv(cli, jar))
    save()
    before = demo.snapshot_tree(tmp)
    _progress("installed-build: starting compiler child")
    compiled = demo.run_child(test, log, "installed-build", shared._limited(commands["installed_build"]), work, COMPILE_TIMEOUT, env)
    _progress("installed-build: compiler child returned")
    demo.retain_build(log, "installed", work / FIXTURE.name, jar)
    _compiled(test, compiled, jar)
    test.assertTrue(jar.is_file())
    test.assertEqual(demo.snapshot_tree(work), {FIXTURE.name, "program.jar"})
    _clean(test, tmp, before)
    bindings["produced_jar"] = shared._file_binding(jar)
    copy_dir = demo.fresh_work(test, "opt-level-copy-")
    copied = copy_dir / f"opt-level-{uuid.uuid4().hex}.jar"
    test.assertFalse(copy_dir.is_relative_to(prefix))
    shutil.copy2(jar, copied)
    test.assertEqual(list(copy_dir.iterdir()), [copied])
    test.assertEqual(shared._file_binding(copied)["sha256"], bindings["produced_jar"]["sha256"])
    bindings["copied_jar"] = shared._file_binding(copied)
    with zipfile.ZipFile(copied) as archive:
        test.assertEqual(len(archive.namelist()), len(set(archive.namelist())))
        record["entry_attribution"] = _entry_evidence(test, archive)
        for path, saved in ((tree.ENTRY_PATH, "entry.json"), (LINK_PATH, "entry.link.json"),
                            ("META-INF/MANIFEST.MF", "manifest.mf")):
            (log / saved).write_bytes(archive.read(path))
    save()
    shared._check_process_probe(test, copied.name, copy_dir, env)
    for number in (1, 2):
        before, home_before = demo.snapshot_tree(tmp), demo.snapshot_tree(home)
        guest_profile = log / f"jar-{number}.sb"
        guest_profile.write_text(sandbox.profile(work=tmp.resolve(), executable=(jdk / "bin/java").resolve(),
            readable=[copied.resolve()], jdk=jdk, literals=(copy_dir.resolve(),)))
        command = [sandbox.SANDBOX_EXEC, "-f", str(guest_profile), str(jdk / "bin/java"),
                   "-Xmx1g", "-XX:ActiveProcessorCount=4", "-jar", str(copied)]
        commands[f"jar_{number}"] = command
        save()
        _progress(f"copied-jar: starting launch {number}")
        ran = demo.run_child(test, log, f"jar-{number}", shared._limited(command), copy_dir, demo.RUN_TIMEOUT, env)
        _progress(f"copied-jar: launch {number} returned")
        test.assertEqual((ran.returncode, ran.stdout, ran.stderr), (0, native.stdout, b""))
        _clean(test, tmp, before)
        test.assertEqual(demo.snapshot_tree(home) - home_before, set())
        ok, owned = demo.pgrep_marker(copied.name)
        test.assertTrue(ok, f"owned process query unavailable: {owned}")
        test.assertEqual(owned, [])
        shared._assert_file_bindings(test, bindings)
    shared._assert_file_bindings(test, bindings)
    record["status"] = "passed original O2 source, native oracle, copied JAR twice"
    record["native_stdout_sha256"] = _sha(native.stdout)
    save()


class NativeCliOptLevel(unittest.TestCase):
    def test_non_native_switch(self):
        _run(self)


class PureOptLevel(unittest.TestCase):
    def evidence_archive(self, link=None):
        # Partial in-memory metadata controls, never a source/runtime oracle.
        wrapper = {"entity": "binding", "unit": "main", "module": "Main", "name": "wrapper", "ns": "v"}
        handler = {"entity": "binding", "unit": "ghc-internal", "module": "GHC.Internal.TopHandler",
                   "name": "runMainIO", "ns": "v"}
        value = {"format": "ghc-jvm-link", "version": 2, "rts_abi": RTS_ABI,
                 "unit": "main", "module": "Main", "class": OWNER,
                 "bindings": [{"id": copy.deepcopy(tree.ENTRY_ID), "kind": "function", "label": 7,
                               "refs": [copy.deepcopy(wrapper)]},
                              {"id": copy.deepcopy(wrapper), "kind": "caf", "label": 9,
                               "refs": [copy.deepcopy(handler)]}],
                 "imports": [{"id": copy.deepcopy(handler)}]}
        if link is not None:
            value = link
        # Raw JSON permits deliberately malformed negative labels in controls;
        # this is not a producer/golden or a claim that its RTS parser admits them.
        files = {LINK_PATH: json.dumps(value, sort_keys=True, separators=(",", ":")).encode(),
                 tree.ENTRY_PATH: canonical.render(tree.EXPECTED_ENTRY),
                 OWNER + ".class": b"fake Main class; evidence only",
                 "META-INF/MANIFEST.MF": b"Manifest-Version: 1.0\r\nMain-Class: ghcjvm.rts.JarMain\r\n\r\n",
                 "ghcjvm/rts/JarMain.class": b"fake launcher; evidence only"}
        names = list(files)
        return value, files, names, SimpleNamespace(read=files.__getitem__, namelist=lambda: names)

    def test_real_metadata_proof_needs_no_bundled_document(self):
        _, files, _, archive = self.evidence_archive()
        self.assertNotIn(tree.DOC_PATH, files)
        proof = _entry_evidence(self, archive)
        self.assertEqual(proof["root_label"], 7)
        self.assertEqual(proof["link_sha256"], _sha(files[LINK_PATH]))
        self.assertEqual(proof["class_sha256"], _sha(files[OWNER + ".class"]))
        self.assertEqual(proof["reachable_runMainIO"][0]["name"], "runMainIO")

    def test_missing_duplicate_link_class_entry_manifest_and_launcher_refuse(self):
        for path in (LINK_PATH, OWNER + ".class", tree.ENTRY_PATH, "META-INF/MANIFEST.MF", "ghcjvm/rts/JarMain.class"):
            for duplicate in (False, True):
                _, _, names, archive = self.evidence_archive()
                names.append(path) if duplicate else names.remove(path)
                with self.subTest(path=path, duplicate=duplicate), self.assertRaises(AssertionError):
                    _entry_evidence(self, archive)

    def test_entry_root_full_identity_and_reference_reachability_are_required(self):
        original, _, _, _ = self.evidence_archive()
        missing = copy.deepcopy(original)
        missing["bindings"].pop(0)
        duplicate = copy.deepcopy(original)
        duplicate["bindings"].append(copy.deepcopy(duplicate["bindings"][0]))
        wrong_identity = copy.deepcopy(original)
        wrong_identity["bindings"][0]["id"]["ord"] = 0
        unreachable = copy.deepcopy(original)
        # The valid runMainIO reference remains in an unrelated binding.
        unreachable["bindings"][0]["refs"] = []
        for link in (missing, duplicate, wrong_identity, unreachable):
            _, _, _, archive = self.evidence_archive(link)
            with self.assertRaises(AssertionError):
                _entry_evidence(self, archive)

    def test_full_ref_ids_imports_and_no_false_short_name_alias(self):
        original, _, _, _ = self.evidence_archive()
        mutants = []
        for field, value in (("ord", 0), ("module", "Other"), ("unit", "other"),
                             ("ns", "f"), ("parent", "wrong")):
            changed = copy.deepcopy(original)
            changed["bindings"][0]["refs"][0][field] = value
            mutants.append(changed)
        for field, value in (("ord", 0), ("ns", "d"), ("name", "runMainIOTextOnly")):
            changed = copy.deepcopy(original)
            changed["bindings"][1]["refs"][0][field] = value
            mutants.append(changed)
        missing_import = copy.deepcopy(original)
        missing_import["imports"] = []
        duplicate_import = copy.deepcopy(original)
        duplicate_import["imports"] *= 2
        mutants.extend([missing_import, duplicate_import])
        for link in mutants:
            _, _, _, archive = self.evidence_archive(link)
            with self.assertRaises(AssertionError):
                _entry_evidence(self, archive)

    def test_module_owner_abi_and_root_kind_label_mutations_refuse(self):
        original, _, _, _ = self.evidence_archive()
        for field, value in (("format", "wrong"), ("version", True), ("unit", "other"),
                             ("module", "Other"), ("class", "hs/other/Main"), ("rts_abi", "wrong")):
            changed = copy.deepcopy(original)
            changed[field] = value
            with self.assertRaises(AssertionError):
                _entry_evidence(self, self.evidence_archive(changed)[3])
        for field, value in (("kind", "refused"), ("label", True), ("label", -1)):
            changed = copy.deepcopy(original)
            changed["bindings"][0][field] = value
            with self.assertRaises(AssertionError):
                _entry_evidence(self, self.evidence_archive(changed)[3])

    def test_changed_duplicate_or_folded_manifest_launcher_refuses(self):
        for manifest in (b"Main-Class: wrong.Main\r\n\r\n",
                         b"Main-Class: ghcjvm.rts.JarMain\r\nMain-Class: ghcjvm.rts.JarMain\r\n\r\n",
                         b"Main-Class: ghcjvm.rts.JarMain\r\n suffix\r\n\r\n"):
            _, files, _, archive = self.evidence_archive()
            files["META-INF/MANIFEST.MF"] = manifest
            with self.assertRaises(AssertionError):
                _entry_evidence(self, archive)

    def test_duplicate_json_link_fields_refuse(self):
        _, files, _, archive = self.evidence_archive()
        files[LINK_PATH] = b'{"class":"hs/main/Main","class":"hs/main/Main"}'
        with self.assertRaises(ValueError):
            _entry_evidence(self, archive)

    def test_pinned_original_source_declaration_and_golden(self):
        self.assertEqual(_sha(FIXTURE.read_bytes()), SOURCE_SHA)
        self.assertEqual(_sha(GOLDEN.read_bytes()), GOLDEN_SHA)
        self.assertEqual(_sha(DECLARATIONS.read_bytes()), ALL_T_SHA)
        self.assertIn(DECLARATION, DECLARATIONS.read_text().splitlines())
        self.assertEqual(len(GOLDEN.read_bytes()), 47)

    def test_public_native_O2_request_keeps_original_filename_and_options(self):
        self.assertEqual(_compile_argv("/owned/cli", "/owned/program.jar"),
                         ["/owned/cli", "+RTS", "-M384m", "-RTS", "-O2",
                          "NonNativeSwitch.hs", "-o", "/owned/program.jar"])
        self.assertEqual(_native_argv("/owned/native"),
                         [str(shared.PINNED_GHC), "+RTS", "-M384m", "-RTS", "-O2",
                          "-rtsopts", "NonNativeSwitch.hs", "-o", "/owned/native"])

    def test_compiler_sandbox_exactly_once(self):
        argv = _compiler_child("/owned/compiler.sb", _compile_argv("/owned/cli", "/owned/program.jar"))
        self.assertEqual(argv[:4], [sandbox.SANDBOX_EXEC, "-f", "/owned/compiler.sb", "/owned/cli"])
        self.assertEqual(argv.count(sandbox.SANDBOX_EXEC), 1)

    def test_success_needs_raw_progress_diagnostics_and_status(self):
        good = SimpleNamespace(returncode=0,
            stdout=b"Compiling NonNativeSwitch.hs\nLinking program.jar\n", stderr=b"")
        _compiled(self, good, "/owned/program.jar")
        for change in (dict(returncode=1), dict(stdout=b""), dict(stdout=good.stdout + b"extra\n"),
                       dict(stderr=b"diagnostic")):
            with self.assertRaises(AssertionError):
                _compiled(self, SimpleNamespace(**(vars(good) | change)), "/owned/program.jar")

    def test_progress_is_honestly_flushed(self):
        with mock.patch("builtins.print") as output:
            _progress("installed-build: starting compiler child")
        output.assert_called_once_with("[native-cli-opt-level] installed-build: starting compiler child", flush=True)


if __name__ == "__main__":
    unittest.main()
