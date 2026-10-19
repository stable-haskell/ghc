#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""One original Int8X16 pack/add/unpack source and a native scalar reference.

Pure controls, no children or writes:
  python3 -B tests/e2e/test_compiled_simd_integer_smoke.py PureSimdSmoke -v
Actual singleton, ONLY inside the existing admitted complete-tree controller:
  GHC_JVM_NATIVE_PLAN_LEASED=1 GHC_JVM_DEMO_CMD=/ABS/PREFIX/bin/jvm-unknown-java25-ghc \
    GHC_JVM_TEST_COMPILER_PROFILE=/ABS/owned/compiler.sb \
    python3 -B tests/e2e/test_compiled_simd_integer_smoke.py CompiledSimdIntegerSmoke.test_pack_add_unpack -v

Fresh native GHC compiles ONLY Reference.hs (scalar Integer arithmetic), then
the installed native CLI compiles the unchanged vector Main.hs. Both receive
the caller-bound compiler sandbox exactly once, CPU60 and compile300 bounds.
The copied-only standalone JAR uses the installed JDK25, JVM1G/four cores and
the existing guest sandbox/cleanup helpers. Raw streams and observed native
run cwd/argv are retained by those helpers. The outer controller must bind
all tools/resources/paths and admit wall/RSS/process/log bounds; env markers
and profile existence are prerequisites, not admission. Skips are NOT PASS.

The default-off --save-main-jstg diagnostic must retain the exact assembled
document and source/document/JAR-bound receipt. A bounded, source-specific
strict-case dataflow proof checks pack/add/unpack and both runtime formals.
Full-identity document/link reachability is STATIC evidence, not a claim that
static reachability alone proves execution. Two different seed pairs must
also match fresh scalar runs and exact lanes through the SAME copied JAR.
It never forces a worker/plan, captures via a second pipeline, or substitutes a fixture.
No native-vector, float, memory, division or broad SIMD claim follows here.
Actual compilation/native/JVM execution is UNRUN until Root admits a window.
The selected install must first contain the maintained --save-main-jstg
implementation; the earlier 82c/651 binary cannot supply this evidence.
"""
from __future__ import annotations

import importlib.util
import copy
import json
from pathlib import Path
import re
import sys
import unittest
import zipfile

ROOT = Path(__file__).resolve().parents[2]
SPEC = importlib.util.spec_from_file_location("installed_basics_for_compiled_simd_integer_smoke",
    ROOT / "tests/e2e/test_native_installed_cli_basics.py")
assert SPEC is not None and SPEC.loader is not None
basics = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = basics
SPEC.loader.exec_module(basics)
common, demo = basics.common, basics.demo
FIXTURES = ROOT / "tests/e2e/fixtures/compiled_simd_integer_smoke"
SOURCE_SHA = "27ca1197e5b8de6e1416ff980890dfb253da48317c693d5bc890b35819f2a6f4"
REFERENCE_SHA = "edbc559d05bde44050ace09c0ecbcd0777e5a7608f0706439d587202b120c978"
LEFT = (127, -128, -1, 0, 1, 126, -127, 64, -64, 100, -100, 42, -42, 7, -7, 5)
RIGHT = (1, -1, 1, 0, -1, 2, -2, 64, -65, 100, -100, -42, 42, 121, -122, 126)
SEED_PAIRS = ((0, 0), (1, -2))
OPERATIONS = ("packInt8X16#", "plusInt8X16#", "unpackInt8X16#")
VEC = "vec:16:int8"
canonical = common.canonical


def _sources(test):
    result = {}
    for name, digest in (("Main.hs", SOURCE_SHA), ("Reference.hs", REFERENCE_SHA)):
        path = FIXTURES / name
        test.assertTrue(path.is_file(), "missing original fixture: " + str(path))
        result[name] = path.read_bytes()
        test.assertEqual(basics._sha(result[name]), digest, "original fixture changed: " + name)
    return result


def _signed_byte(value):
    # Independent fixed-bit decoding, rather than the Haskell reference's mod
    # formula. Keep all eight bits, then subtract the sign bit's weight.
    bits = tuple((value >> bit) & 1 for bit in range(8))
    return sum(bits[bit] << bit for bit in range(7)) - (bits[7] << 7)


def _expected(seeds=(0, 0)):
    return tuple(_signed_byte(left + seeds[0] + right + seeds[1]) for left, right in zip(LEFT, RIGHT))


def _observations(test, stdout, seeds=(0, 0)):
    test.assertIsInstance(stdout, bytes)
    lines = stdout.split(b"\n")
    test.assertEqual(len(lines), 17, "expected exactly sixteen LF-terminated lane observations")
    test.assertEqual(lines[-1], b"")
    test.assertTrue(all(re.fullmatch(rb"(?:0|-?[1-9][0-9]*)", line) for line in lines[:-1]),
                    "lane observations must use canonical signed decimal and literal LF")
    values = tuple(map(int, lines[:-1]))
    test.assertTrue(all(-128 <= value <= 127 for value in values))
    test.assertEqual(values, _expected(seeds), "signed wrap result or lane order differs")
    return values


def _commands(cli, java, native, copied, capture):
    if not capture.is_absolute() or any(char in str(capture) for char in "\0\r\n"):
        raise ValueError("absolute capture destination required")
    commands = {
        "native_compile": [str(basics.PINNED_GHC), "+RTS", "-M384m", "-RTS", "-O1",
                           "-rtsopts", "Reference.hs", "-o", str(native)],
        "installed_compile": [str(cli), "+RTS", "-M384m", "-RTS", "-O1",
                              "--save-main-jstg", str(capture), "Main.hs"],
    }
    for index, seeds in enumerate(SEED_PAIRS, 1):
        args = list(map(str, seeds))
        commands[f"native_run_{index}"] = [str(native), "+RTS", "-M384m", "-RTS", *args]
        commands[f"java_run_{index}"] = [str(java), "-Xmx1g", "-XX:ActiveProcessorCount=4", "-jar", str(copied), *args]
    return commands


def _identity_key(identity):
    if not isinstance(identity, dict):
        raise ValueError("identity is not an object")
    if identity.get("entity") == "constructor":
        if (set(identity) != {"entity", "unit", "module", "name", "ns"} or identity.get("ns") != "d"
                or not all(isinstance(identity[field], str) and identity[field] for field in ("unit", "module", "name"))):
            raise ValueError("constructor identity differs")
        return canonical.render(identity)
    required = {"entity", "name", "ns"}
    if not required <= identity.keys() or not identity.keys() <= required | {"unit", "module", "ord", "parent"}:
        raise ValueError("identity fields differ")
    if identity["entity"] != "binding" or identity["ns"] not in ("v", "f"):
        raise ValueError("binding identity required")
    for key in ("name", "unit", "module"):
        if key in identity and (not isinstance(identity[key], str) or not identity[key]):
            raise ValueError("identity text differs")
    if ("unit" in identity) != ("module" in identity) or "unit" not in identity and "ord" not in identity:
        raise ValueError("global pair or local ordinal missing")
    if "ord" in identity and not common._ordinal(identity["ord"]):
        raise ValueError("noncanonical ordinal")
    if ("parent" in identity) != (identity["ns"] == "f") or "parent" in identity and not isinstance(identity["parent"], str):
        raise ValueError("identity namespace/parent differs")
    return canonical.render(identity)


def _expr_nodes(rhs):
    """Walk one RHS, excluding lazy let RHSs until their exact ID is referenced."""
    pending = [rhs.get("body") if rhs.get("kind") == "closure" else rhs]
    count = 0
    while pending:
        node = pending.pop()
        count += 1
        if count > 262144:
            raise ValueError("bounded expression walk exceeded")
        if not isinstance(node, dict):
            raise ValueError("malformed expression")
        yield node
        kind = node.get("e")
        if kind in ("let", "let-no-escape", "tick"):
            pending.append(node["body"])
        elif kind == "case":
            pending.append(node["scrut"])
            pending.extend(alt["rhs"] for alt in node["alts"])
        elif kind not in ("app", "con", "op", "lit") and node.get("kind") != "con":
            raise ValueError("unsupported expression in source graph")


def _definitions(document):
    definitions = {}
    pending = list(common._top_entries(document))
    while pending:
        entry = pending.pop()
        identity = entry["binder"]["id"]
        if identity.get("entity") != "binding":
            raise ValueError("top/local binder must be a binding")
        key = _identity_key(identity)
        if key in definitions or len(definitions) >= 65537:
            raise ValueError("duplicate full binder identity or graph bound")
        definitions[key] = entry
        rhs = entry.get("rhs")
        if rhs is not None:
            for node in _expr_nodes(rhs):
                if node.get("e") in ("let", "let-no-escape"):
                    pending.extend(node["binds"])
    return definitions


def _reachable(definitions, root):
    pending, reached, references = [_identity_key(root)], set(), set()
    while pending:
        key = pending.pop()
        if key in reached or key not in definitions:
            continue
        reached.add(key)
        rhs = definitions[key].get("rhs")
        if rhs is None:
            continue
        for node in _expr_nodes(rhs):
            targets = ([node["fun"]] if node.get("e") == "app" else [])
            targets += [arg["var"] for arg in node.get("args", []) if "var" in arg]
            for target in targets:
                ref = _identity_key(target)
                references.add(ref)
                pending.append(ref)
    return reached, references


def _typed_chain(test, document, raw, definitions):
    rhs = raw["rhs"]
    test.assertEqual(rhs.get("kind"), "closure")
    test.assertEqual(rhs.get("update"), "reentrant")
    test.assertEqual(rhs.get("free"), [])
    test.assertEqual(rhs.get("type_reps"), ["lifted"])
    formals = rhs["args"]
    test.assertEqual(len(formals), 2)
    env, packs, pack_seeds, adds, unpacks = {}, [], [], [], []
    for index, binder in enumerate(formals):
        test.assertTrue(common._local(binder["id"]))
        test.assertEqual(binder["reps"], ["int"])
        key = _identity_key(binder["id"])
        test.assertNotIn(key, env)
        env[key] = ("int", frozenset((index,)), ("seed", index))
    scoped = set(env)
    def operand(arg):
        if set(arg) == {"var"}:
            return env[_identity_key(arg["var"])]
        literal = arg.get("lit", {})
        test.assertEqual(set(literal), {"l", "type", "value"})
        test.assertEqual((literal["l"], literal["type"]), ("number", "int"))
        test.assertRegex(literal["value"], r"^(?:0|-?[1-9][0-9]*)$")
        test.assertTrue(-(1 << 63) <= int(literal["value"]) < (1 << 63))
        return "int", frozenset(), ("literal", literal["value"])
    body, step = rhs["body"], 0
    while body.get("e") == "case":
        step += 1
        test.assertLessEqual(step, 256)
        operation = body["scrut"]
        test.assertEqual(set(operation), {"e", "op", "args", "result_reps"})
        test.assertEqual(operation["e"], "op", "unsupported non-primitive strict-case shape")
        test.assertEqual(set(operation["op"]), {"k", "name"})
        test.assertEqual(operation["op"]["k"], "primop")
        name, args = operation["op"]["name"], list(map(operand, operation["args"]))
        dependencies = frozenset().union(*(arg[1] for arg in args))
        if name in ("+#", "-#", "intToInt8#", "int8ToInt#"):
            inputs, output = {"+#": (["int", "int"], "int"), "-#": (["int", "int"], "int"),
                              "intToInt8#": (["int"], "int8"), "int8ToInt#": (["int8"], "int")}[name]
        elif name == OPERATIONS[0]:
            inputs, output = ["int8"] * 16, VEC
            test.assertLess(len(packs), 2)
            test.assertIn(dependencies, (frozenset((0,)), frozenset((1,))), "pack lost its runtime seed")
            test.assertTrue(all(arg[1] == dependencies for arg in args))
            test.assertNotIn(dependencies, pack_seeds, "both packs use the same seed")
            pack_seeds.append(dependencies)
            packs.append(("op", step))
        elif name == OPERATIONS[1]:
            inputs, output = [VEC, VEC], VEC
            test.assertCountEqual([arg[2] for arg in args], packs)
            test.assertEqual(len(packs), 2, "add must consume two distinct original packs")
            adds.append(("op", step))
        elif name == OPERATIONS[2]:
            inputs, output = [VEC], "int8"
            test.assertEqual([arg[2] for arg in args], adds)
            test.assertEqual(len(adds), 1, "unpack must consume the original vector add")
            unpacks.append(("op", step))
        else:
            raise ValueError("unsupported rawAdd primitive: " + name)
        test.assertEqual([arg[0] for arg in args], inputs, "typed operand shape differs")
        result_reps = [output] * (16 if name == OPERATIONS[2] else 1)
        test.assertEqual(operation["result_reps"], result_reps)
        test.assertEqual(body["binder"]["reps"], result_reps)
        test.assertTrue(common._local(body["binder"]["id"]))
        case_key = _identity_key(body["binder"]["id"])
        test.assertNotIn(case_key, scoped, "duplicate case-binder identity")
        scoped.add(case_key)
        test.assertEqual(len(body["alts"]), 1, "rawAdd proof needs a straight-line strict chain")
        alt = body["alts"][0]
        if name == OPERATIONS[2]:
            test.assertTrue(common._same(body["alt_type"], {"t": "multi", "arity": 16}))
            test.assertEqual(len(alt["binders"]), 16)
            constructors = [c for c in document["constructors"] if common._same(c["id"], alt["con"].get("con"))]
            test.assertEqual(alt["con"].get("c"), "data")
            test.assertEqual(len(constructors), 1)
            test.assertEqual(constructors[0].get("unboxed"), "tuple")
            test.assertIs(type(constructors[0].get("rep_arity")), int)
            test.assertEqual(constructors[0]["rep_arity"], 16)
            binders = alt["binders"]
        else:
            test.assertTrue(common._same(body["alt_type"], {"t": "prim", "rep": output}))
            test.assertEqual(alt["con"], {"c": "default"})
            test.assertEqual(alt["binders"], [])
            binders = [body["binder"]]
        for binder in binders:
            test.assertTrue(common._local(binder["id"]))
            test.assertEqual(binder["reps"], [output])
            key = _identity_key(binder["id"])
            test.assertNotIn(key, env, "duplicate scoped operand identity")
            if name == OPERATIONS[2]:
                test.assertNotIn(key, scoped, "duplicate alternative-binder identity")
                scoped.add(key)
            env[key] = output, dependencies, ("op", step)
        body = alt["rhs"]
    test.assertEqual((len(packs), len(adds), len(unpacks)), (2, 1, 1), "original SIMD chain missing")
    raw_reached, references = _reachable(definitions, raw["binder"]["id"])
    counts = {name: 0 for name in OPERATIONS}
    for key in raw_reached:
        if definitions[key].get("rhs") is not None:
            for node in _expr_nodes(definitions[key]["rhs"]):
                if node.get("e") == "op" and node.get("op", {}).get("name") in counts:
                    counts[node["op"]["name"]] += 1
    test.assertEqual(counts, dict(zip(OPERATIONS, (2, 1, 1))), "reachable original SIMD operation counts differ")
    lanes = [key for key, value in env.items() if value[2] == unpacks[0]]
    test.assertEqual(len(lanes), 16)
    test.assertTrue(set(lanes) <= references, "an unpacked lane is unused")
    return {"packs": 2, "adds": 1, "unpacks": 1, "shape": VEC, "runtime_formals": [b["id"] for b in formals]}


def _capture_proof(test, receipt_bytes, document_bytes, source, jar_hash, entry, link):
    test.assertLessEqual(len(receipt_bytes), 4096)
    test.assertLessEqual(len(document_bytes), 1048576)
    receipt = common._json(receipt_bytes)
    test.assertEqual(set(receipt), {"schema_version", "phase", "source_sha256", "jstg_sha256", "jar_sha256"})
    test.assertIs(type(receipt["schema_version"]), int)
    test.assertEqual(receipt["schema_version"], 1)
    test.assertEqual(receipt["phase"], "assembled")
    for key, value in (("source_sha256", basics._sha(source)), ("jstg_sha256", basics._sha(document_bytes)), ("jar_sha256", jar_hash)):
        test.assertEqual(receipt[key], value, "capture receipt " + key + " differs")
    document = canonical.parse(document_bytes)
    test.assertTrue(common._same(document.get("module"), {"unit": "main", "name": "Main"}))
    test.assertEqual((document.get("format"), document.get("version"), document.get("opt")), ("jstg", "2.2-draft", "-O1"))
    test.assertTrue(common._same(document.get("profile"), {"jstg_abi": "jstg-2.2-draft", "machine_model": "jvm64",
        "profile_id": "stable-ghc-9.14", "source_profile": "stable-ghc-9.14", "word_bits": 64}))
    test.assertIn("vec", document["requires"])
    definitions = _definitions(document)
    root = _identity_key(entry["root_identity"])
    test.assertIn(root, definitions, "recorded entry absent from actual captured document")
    raw = [row for row in common._top_entries(document) if all(row["binder"]["id"].get(k) == v
           for k, v in {"unit": "main", "module": "Main", "name": "rawAdd", "ns": "v"}.items())]
    test.assertEqual(len(raw), 1, "one original full rawAdd identity required")
    test.assertEqual(raw[0]["binder"]["reps"], ["lifted"])
    selected = _identity_key(raw[0]["binder"]["id"])
    reached, _ = _reachable(definitions, entry["root_identity"])
    test.assertIn(selected, reached, "SIMD operations occur only in a dead/unused worker")
    # Nonliteral two-argument application retains the runtime seed boundary.
    calls = [node for key in reached if definitions[key].get("rhs") is not None
             for node in _expr_nodes(definitions[key]["rhs"])
             if node.get("e") == "app" and _identity_key(node["fun"]) == selected]
    test.assertTrue(any(len(node["args"]) == 2 and all(set(arg) == {"var"} for arg in node["args"]) for node in calls))
    rows = [row for row in link["bindings"] if common._same(row["id"], raw[0]["binder"]["id"])]
    test.assertEqual(len(rows), 1, "full rawAdd identity not uniquely compiled")
    test.assertEqual((rows[0].get("kind"), rows[0].get("arity")), ("function", 2))
    test.assertIs(type(rows[0]["arity"]), int)
    test.assertEqual(rows[0].get("arg_reps"), ["int", "int"])
    test.assertEqual(rows[0].get("result_reps"), ["lifted"])
    test.assertTrue(common._ordinal(rows[0].get("label")))
    linked = {}
    test.assertLessEqual(len(link["bindings"]), 65537)
    for row in link["bindings"]:
        key = _identity_key(row["id"])
        test.assertNotIn(key, linked, "duplicate full link identity")
        linked[key] = row
    pending, linked_reached = [root], set()
    while pending:
        key = pending.pop()
        if key in linked_reached or key not in linked:
            continue
        linked_reached.add(key)
        test.assertNotEqual(linked[key].get("kind"), "refused")
        pending.extend(_identity_key(ref) for ref in linked[key]["refs"])
    test.assertIn(selected, linked_reached, "rawAdd is not reachable in actual compiler link metadata")
    return {"status": "STATIC_TYPED_PROOF", "receipt": receipt, "worker": raw[0]["binder"]["id"], "label": rows[0]["label"],
            "operations": _typed_chain(test, document, raw[0], definitions),
            "claim": "assembled source/DOC/JAR-bound typed dataflow and static full-identity reachability; execution checked separately"}


def _read_capture(test, capture, source, jar, entry):
    test.assertTrue(capture.is_dir() and not capture.is_symlink(), "fresh capture directory missing")
    test.assertEqual({path.name for path in capture.iterdir()}, {"Main.jstg.json", "receipt.json"})
    for name in ("Main.jstg.json", "receipt.json"):
        test.assertFalse((capture / name).is_symlink())
        test.assertTrue((capture / name).is_file())
        test.assertLessEqual((capture / name).stat().st_size, 4096 if name == "receipt.json" else 1048576)
    with zipfile.ZipFile(jar) as archive:
        link = common._json(archive.read("hs/main/Main.link.json"))
    return _capture_proof(test, (capture / "receipt.json").read_bytes(), (capture / "Main.jstg.json").read_bytes(),
                          source, basics._sha(jar.read_bytes()), entry, link)


def _entry_evidence(test, jar):
    # Reuse the ordinary Main/link/runMainIO reference proof unchanged. Its
    # result explicitly disclaims AST proof; the capture proof stays separate.
    spec = importlib.util.spec_from_file_location("ordinary_entry_for_compiled_simd_integer_smoke",
        ROOT / "tests/e2e/test_native_cli_opt_level.py")
    assert spec is not None and spec.loader is not None
    helper = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = helper
    spec.loader.exec_module(helper)
    with zipfile.ZipFile(jar) as archive:
        return helper._entry_evidence(test, archive)


def _run_case(test):
    sources = _sources(test)  # Missing originals fail before setup or children.
    pro = basics._prologue(test, "compiled-simd-integer")
    work = {name: demo.fresh_work(test, "compiled-simd-" + name + "-")
            for name in ("native", "installed", "copy", "native-home")}
    (work["native"] / "Reference.hs").write_bytes(sources["Reference.hs"])
    (work["installed"] / "Main.hs").write_bytes(sources["Main.hs"])
    native, jar = work["native"] / "reference", work["installed"] / "Main.jar"
    copied = work["copy"] / "simd-integer-smoke.jar"
    capture = work["installed"] / "capture"
    test.assertFalse(capture.exists() or capture.is_symlink(), "capture destination must be fresh")
    commands = _commands(pro.cli, pro.java, native, copied, capture)
    files = basics._stable_files(pro) | {
        "smoke_test": Path(__file__), "basics_helper": Path(basics.__file__),
        "demo_helper": Path(demo.__file__), "lease_helper": Path(basics.plan_mvp.__file__),
        "sandbox_helper": Path(common.jvm_sandbox.__file__),
        "procgroup_helper": ROOT / "scripts/procgroup.py", "env_helper": ROOT / "scripts/agent_env.py",
        "entry_helper": ROOT / "tests/e2e/test_native_cli_opt_level.py",
        "canonical_helper": Path(canonical.__file__),
        "native_ghc": basics.PINNED_GHC, "sandbox_exec": Path(common.jvm_sandbox.SANDBOX_EXEC),
        "cpu_shell": Path("/bin/sh"), "probe_sleep": Path("/bin/sleep"),
        "original_vector": FIXTURES / "Main.hs", "original_reference": FIXTURES / "Reference.hs",
        "vector_source": work["installed"] / "Main.hs", "scalar_source": work["native"] / "Reference.hs",
    }
    bindings = basics._record_inputs(test, pro.logdir, files=files, commands=commands)
    record = dict(selected_programs=1, vector_shape="Int8X16#", lane_observations_per_launch=16,
        operations_required=list(OPERATIONS), runtime_seed_pairs=list(SEED_PAIRS),
        native_compile="UNRUN", native_reference=[], installed_compile="UNRUN",
        copied_launch_attempts=0, copied_launches=0,
        captured_operation_attribution="UNSATISFIED")
    try:
        record["native_compile"] = "HELPER_INVOKED"
        built = basics._compile(test, pro, "reference-compile", commands["native_compile"], work["native"])
        demo.retain_build(pro.logdir, "reference", work["native"] / "Reference.hs", native)
        record["native_compile_returncode"] = built.returncode
        test.assertEqual(built.returncode, 0, "fresh scalar native compilation failed")
        test.assertTrue(native.is_file())
        references = []
        for index, seeds in enumerate(SEED_PAIRS, 1):
            print(f"[compiled-simd] fresh scalar reference {index}: starting", flush=True)
            observation = dict(seeds=seeds, state="HELPER_INVOKED")
            record["native_reference"].append(observation)
            reference = common._run_native_oracle(test, pro.logdir / f"reference-run-{index}",
                commands[f"native_run_{index}"], native, work["native-home"])
            observation.update(state="RETURNED", status=reference.status, ended=reference.ended,
                stdout_sha256=basics._sha(reference.stdout), stderr_sha256=basics._sha(reference.stderr))
            test.assertIsNone(reference.ended)
            test.assertEqual(reference.status, 0)
            test.assertEqual(reference.stderr, b"")
            _observations(test, reference.stdout, seeds)
            references.append(reference.stdout)
        test.assertNotEqual(references[0], references[1], "runtime seed pairs must discriminate a constant artifact")
        print("[compiled-simd] both scalar references returned; installed compilation next", flush=True)
        record["installed_compile"] = "HELPER_INVOKED"
        built = basics._compile(test, pro, "installed-compile", commands["installed_compile"], work["installed"])
        demo.retain_build(pro.logdir, "vector", work["installed"] / "Main.hs", jar)
        demo.retain_build(pro.logdir, "capture", capture / "Main.jstg.json", capture / "receipt.json")
        record["installed_compile"] = dict(returncode=built.returncode)
        test.assertEqual(built.returncode, 0, "original vector source refused or failed; retain this reproducer")
        test.assertEqual(built.stdout, b"Compiling Main.hs\nLinking Main.jar\n")
        test.assertEqual(built.stderr, b"")
        test.assertTrue(jar.is_file())
        record["entry_reference_evidence"] = _entry_evidence(test, jar)
        record["jar_sha256"] = basics._sha(jar.read_bytes())
        record["captured_operation_attribution"] = _read_capture(test, capture, sources["Main.hs"], jar,
                                                                record["entry_reference_evidence"])
        capture_bindings = {name: basics._file_binding(capture / name) for name in ("Main.jstg.json", "receipt.json")}
        basics._place_only_jar(test, pro, jar, copied)
        common.shared._check_process_probe(test, copied.name, work["copy"], pro.env)
        record["copied_jar"] = []
        for index, seeds in enumerate(SEED_PAIRS, 1):
            before_tmp, before_home = demo.snapshot_tree(pro.tmp), demo.snapshot_tree(pro.home)
            print(f"[compiled-simd] copied-only standalone JAR {index}: starting", flush=True)
            record["copied_launch_attempts"] += 1
            launched = basics._run_jar(test, pro, f"copied-jar-{index}", commands[f"java_run_{index}"], work["copy"])
            record["copied_launches"] += 1
            record["copied_jar"].append(dict(seeds=seeds, returncode=launched.returncode,
                stdout_sha256=basics._sha(launched.stdout), stderr_sha256=basics._sha(launched.stderr)))
            test.assertEqual(launched.returncode, 0)
            test.assertEqual(launched.stderr, b"")
            _observations(test, launched.stdout, seeds)
            test.assertEqual(launched.stdout, references[index - 1], "JAR differs from the fresh scalar reference")
            test.assertEqual(demo.without_jvm_admin(demo.snapshot_tree(pro.tmp) - before_tmp), [])
            test.assertEqual(demo.snapshot_tree(pro.home) - before_home, set())
            ok, pids = demo.pgrep_marker(copied.name)
            test.assertTrue(ok, "owned process census failed")
            test.assertEqual(pids, [])
            test.assertEqual(list(work["copy"].iterdir()), [copied])
            test.assertEqual(basics._sha(copied.read_bytes()), record["jar_sha256"])
            test.assertEqual(basics._sha(jar.read_bytes()), record["jar_sha256"])
            test.assertFalse(any(Path(path).name.startswith(demo.NATIVE_DIR_STEM)
                                 for path in demo.snapshot_tree(pro.tmp)))
        basics._assert_file_bindings(test, capture_bindings)
        record["scalar_jar_comparison"] = "PASS"
    finally:
        # Raw child command/streams already survive every assertion path. Keep
        # the partial outcome even if admission, attribution or execution fails.
        (pro.logdir / "simd-smoke.json").write_text(json.dumps(record, sort_keys=True, indent=2) + "\n")
        basics._assert_file_bindings(test, bindings)


class CompiledSimdIntegerSmoke(unittest.TestCase):
    def test_pack_add_unpack(self):
        _run_case(self)


def _synthetic_capture():
    """Test-local typed fragments, NOT a FullValidation or compiled fixture.

    IO entry/class validity are established separately by the unchanged real
    archive helper; this fixture isolates the capture consumer's obligations.
    """
    def global_id(name, module="Main"):
        return {"entity": "binding", "unit": "main", "module": module, "name": name, "ns": "v"}
    def local(name):
        return {"entity": "binding", "name": name, "ns": "v", "ord": 0}
    def var(name):
        return {"var": local(name)}
    def binder(name, reps):
        return {"id": local(name), "reps": reps}
    def closure(args, body):
        return {"kind": "closure", "update": "reentrant", "ccs": "dont-care", "free": [],
                "args": args, "body": body, "type_reps": ["lifted"]}
    tuple_id = {"entity": "constructor", "unit": "ghc-prim", "module": "GHC.Prim", "name": "Tuple16#", "ns": "d"}
    body = {"e": "app", "fun": {**global_id("observe"), "unit": "test-observer"},
            "args": [var("lane" + str(i)) for i in range(16)]}
    steps = [("intToInt8#", [var("x")], ["int8"], "lx"),
             ("intToInt8#", [var("y")], ["int8"], "ly"),
             (OPERATIONS[0], [var("lx")] * 16, [VEC], "left"),
             (OPERATIONS[0], [var("ly")] * 16, [VEC], "right"),
             (OPERATIONS[1], [var("left"), var("right")], [VEC], "added"),
             (OPERATIONS[2], [var("added")], ["int8"] * 16, "tuple")]
    for name, args, reps, result in reversed(steps):
        unpack = name == OPERATIONS[2]
        body = {"e": "case", "scrut": {"e": "op", "op": {"k": "primop", "name": name}, "args": args, "result_reps": reps},
                "binder": binder(result, reps), "alt_type": {"t": "multi", "arity": 16} if unpack else {"t": "prim", "rep": reps[0]},
                "alts": [{"con": {"c": "data", "con": tuple_id} if unpack else {"c": "default"},
                          "binders": [binder("lane" + str(i), ["int8"]) for i in range(16)] if unpack else [], "rhs": body}]}
    raw_id, root_id = global_id("rawAdd"), global_id("main", ":Main")
    raw = {"binder": {"id": raw_id, "reps": ["lifted"], "exported": False},
           "rhs": closure([binder("x", ["int"]), binder("y", ["int"])], body)}
    root = {"binder": {"id": root_id, "reps": ["lifted"], "exported": True},
            "rhs": closure([binder("seedA", ["int"]), binder("seedB", ["int"])],
                {"e": "app", "fun": raw_id, "args": [var("seedA"), var("seedB")]})}
    document = {"format": "jstg", "version": "2.2-draft", "module": {"unit": "main", "name": "Main"}, "opt": "-O1",
        "profile": {"jstg_abi": "jstg-2.2-draft", "machine_model": "jvm64", "profile_id": "stable-ghc-9.14",
                    "source_profile": "stable-ghc-9.14", "word_bits": 64}, "requires": ["vec"],
        "bindings": [{"kind": "bind", "rec": False, "binds": [row]} for row in (root, raw)],
        "constructors": [{"id": tuple_id, "unboxed": "tuple", "rep_arity": 16}]}
    link = {"bindings": [{"id": raw_id, "kind": "function", "arity": 2, "label": 7,
                          "arg_reps": ["int", "int"], "result_reps": ["lifted"], "refs": []},
                         {"id": root_id, "kind": "caf", "label": 0, "refs": [raw_id]}]}
    return document, {"root_identity": root_id}, link


def _synthetic_bytes(document):
    data = canonical.render(document)
    receipt = {"schema_version": 1, "phase": "assembled", "source_sha256": SOURCE_SHA,
               "jstg_sha256": basics._sha(data), "jar_sha256": "a" * 64}
    return json.dumps(receipt).encode(), data


class PureSimdSmoke(unittest.TestCase):
    def test_original_source_bindings(self):
        sources = _sources(self)
        self.assertIn(b"{-# NOINLINE rawAdd #-}", sources["Main.hs"])
        self.assertNotIn(b"GHC.Exts", sources["Reference.hs"])
        for operation in OPERATIONS:
            self.assertIn(operation.encode(), sources["Main.hs"])
            self.assertNotIn(operation.encode(), sources["Reference.hs"])

    def test_fixed_bits_agree_with_independent_integer_modulo(self):
        for value in range(-512, 513):
            self.assertEqual(_signed_byte(value), (value + 128) % 256 - 128)
        self.assertEqual(len(_expected()), 16)
        self.assertEqual(_expected()[:3], (-128, 127, 0))
        self.assertNotEqual(_expected(SEED_PAIRS[0]), _expected(SEED_PAIRS[1]))

    def test_exact_lanes(self):
        stdout = b"".join(str(value).encode() + b"\n" for value in _expected())
        self.assertEqual(_observations(self, stdout), _expected())
        for mutant in (stdout[:-1], stdout.replace(b"\n", b"\r\n"), stdout + b"0\n",
                       stdout.replace(b"-128\n", b"128\n", 1),
                       b"\n".join(reversed(stdout[:-1].split(b"\n"))) + b"\n",
                       stdout.replace(b"127\n", b"+127\n", 1)):
            with self.subTest(mutant=mutant[:24]), self.assertRaises(AssertionError):
                _observations(self, mutant)

    def test_wrap_and_saturation_are_distinguishable(self):
        saturated = tuple(max(-128, min(127, left + right)) for left, right in zip(LEFT, RIGHT))
        unwrapped = tuple(left + right for left, right in zip(LEFT, RIGHT))
        self.assertNotEqual(_expected(), saturated)
        self.assertNotEqual(_expected(), unwrapped)

    def test_original_argv_keeps_runtime_seeds_and_scalar_reference(self):
        commands = _commands(Path("/install/bin/compiler"), Path("/jdk/bin/java"),
                             Path("/owned/reference"), Path("/copy/program.jar"), Path("/owned/capture"))
        self.assertEqual(commands["native_compile"][-3:], ["Reference.hs", "-o", "/owned/reference"])
        self.assertNotIn("Main.hs", commands["native_compile"])
        self.assertEqual(commands["installed_compile"][-4:], ["-O1", "--save-main-jstg", "/owned/capture", "Main.hs"])
        for index, seeds in enumerate(SEED_PAIRS, 1):
            self.assertEqual(commands[f"native_run_{index}"][-2:], list(map(str, seeds)))
            self.assertEqual(commands[f"java_run_{index}"][-2:], list(map(str, seeds)))
            self.assertEqual(commands[f"java_run_{index}"][1:5], ["-Xmx1g", "-XX:ActiveProcessorCount=4", "-jar", "/copy/program.jar"])
        with self.assertRaises(ValueError):
            _commands(Path("/cli"), Path("/java"), Path("/native"), Path("/jar"), Path("relative/capture"))

    def test_constant_output_fails_the_second_seed_pair(self):
        stdout = b"".join(str(value).encode() + b"\n" for value in _expected(SEED_PAIRS[0]))
        with self.assertRaises(AssertionError):
            _observations(self, stdout, SEED_PAIRS[1])

    def test_capture_positive_and_full_identity_presence(self):
        document, entry, link = _synthetic_capture()
        receipt, data = _synthetic_bytes(document)
        proof = _capture_proof(self, receipt, data, _sources(self)["Main.hs"], "a" * 64, entry, link)
        self.assertEqual(proof["status"], "STATIC_TYPED_PROOF")
        self.assertEqual(proof["operations"]["packs"], 2)
        mutated = copy.deepcopy(link)
        mutated["bindings"][0]["id"]["ord"] = 0
        with self.assertRaises(AssertionError):
            _capture_proof(self, receipt, data, _sources(self)["Main.hs"], "a" * 64, entry, mutated)
        mutated = copy.deepcopy(link)
        mutated["bindings"][1]["refs"] = []
        with self.assertRaisesRegex(AssertionError, "not reachable in actual compiler link"):
            _capture_proof(self, receipt, data, _sources(self)["Main.hs"], "a" * 64, entry, mutated)
        with_constructor = copy.deepcopy(link)
        with_constructor["bindings"][0]["refs"].append({"entity": "constructor", "unit": "ghc-internal",
            "module": "GHC.Internal.Types", "name": "I#", "ns": "d"})
        _capture_proof(self, receipt, data, _sources(self)["Main.hs"], "a" * 64, entry, with_constructor)

    def test_capture_hash_phase_and_typed_schema_refusals(self):
        document, entry, link = _synthetic_capture()
        receipt, data = _synthetic_bytes(document)
        source = _sources(self)["Main.hs"]
        for key, value in (("schema_version", True), ("schema_version", 1.0), ("phase", "published"),
                           ("source_sha256", "b" * 64), ("jstg_sha256", "b" * 64), ("jar_sha256", "b" * 64)):
            mutated = json.loads(receipt)
            mutated[key] = value
            with self.subTest(key=key, value=value), self.assertRaises(AssertionError):
                _capture_proof(self, json.dumps(mutated).encode(), data, source, "a" * 64, entry, link)
        for bad_source, bad_data, bad_jar in ((source + b"\n", data, "a" * 64), (source, data + b" ", "a" * 64), (source, data, "b" * 64)):
            with self.assertRaises(AssertionError):
                _capture_proof(self, receipt, bad_data, bad_source, bad_jar, entry, link)
        changed = json.loads(receipt)
        changed["jstg_sha256"] = basics._sha(data + b" ")
        with self.assertRaises(ValueError):
            _capture_proof(self, json.dumps(changed).encode(), data + b" ", source, "a" * 64, entry, link)
        duplicate = receipt.replace(b'"schema_version": 1', b'"schema_version": 1, "schema_version": 1')
        with self.assertRaises(ValueError):
            _capture_proof(self, duplicate, data, source, "a" * 64, entry, link)

    def test_capture_dead_ops_wrong_shape_and_connections_refuse(self):
        original, entry, link = _synthetic_capture()
        source = _sources(self)["Main.hs"]
        def refused(document):
            receipt, data = _synthetic_bytes(document)
            with self.assertRaises((AssertionError, ValueError, KeyError)):
                _capture_proof(self, receipt, data, source, "a" * 64, entry, link)
        def cases(document):
            current = document["bindings"][1]["binds"][0]["rhs"]["body"]
            result = []
            while current.get("e") == "case":
                result.append(current)
                current = current["alts"][0]["rhs"]
            return result
        for index in (2, 4, 5):
            mutated = copy.deepcopy(original)
            cases(mutated)[index]["scrut"]["op"]["name"] = "missingOriginalOperation#"
            refused(mutated)
        mutated = copy.deepcopy(original)
        cases(mutated)[4]["scrut"]["result_reps"] = ["vec:32:int8"]
        refused(mutated)
        mutated = copy.deepcopy(original)
        cases(mutated)[4]["scrut"]["args"][1] = copy.deepcopy(cases(mutated)[4]["scrut"]["args"][0])
        refused(mutated)
        mutated = copy.deepcopy(original)
        cases(mutated)[5]["scrut"]["args"][0] = copy.deepcopy(cases(mutated)[4]["scrut"]["args"][0])
        refused(mutated)
        mutated = copy.deepcopy(original)
        cases(mutated)[0]["scrut"]["args"] = [{"lit": {"l": "number", "type": "int", "value": "0"}}]
        refused(mutated)
        mutated = copy.deepcopy(original)
        mutated["bindings"][0]["binds"][0]["rhs"]["body"] = {"e": "lit", "lit": {"l": "number", "type": "int", "value": "0"}}
        refused(mutated)  # complete original operations only in a dead top-level worker
        mutated = copy.deepcopy(original)
        raw = mutated["bindings"][1]["binds"][0]
        raw["rhs"]["body"] = {"e": "let", "rec": False,
            "binds": [{"binder": {"id": {"entity": "binding", "name": "unused", "ns": "v", "ord": 0}, "reps": ["lifted"]},
                       "rhs": copy.deepcopy(raw["rhs"])}],
            "body": {"e": "lit", "lit": {"l": "number", "type": "int", "value": "0"}}}
        refused(mutated)  # unused local closure must not contribute operation evidence
        mutated = copy.deepcopy(original)
        cases(mutated)[-1]["alts"][0]["rhs"]["args"].pop()
        refused(mutated)  # all sixteen unpacked lanes must be observed


if __name__ == "__main__":
    unittest.main()
