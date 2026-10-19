#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""One compiled FloatX4 fmadd program, finite inputs/results only.

Pure controls (no children/writes):
  python3 -B tests/e2e/test_compiled_simd_fma_smoke.py PureFmaSmoke -v
Actual singleton, ONLY under the admitted complete-tree outer controller:
  GHC_JVM_NATIVE_PLAN_LEASED=1 GHC_JVM_DEMO_CMD=/ABS/PREFIX/bin/jvm-unknown-java25-ghc \
    GHC_JVM_TEST_COMPILER_PROFILE=/ABS/owned/compiler.sb \
    python3 -B tests/e2e/test_compiled_simd_fma_smoke.py CompiledSimdFmaSmoke.test_float_x4_fmadd -v

The original Main packs three sets of runtime Float32 bits, invokes the real
fmaddFloatX4#, and unpacks four raw observations. Fresh native GHC compiles
the separate scalar fmaddFloat# reference with -mfma (no native vector backend
assumption). Each binary runs the same TWO input sets; both must match exact
non-NaN bits, including signed zeros, and differ between input sets. No NaN
normalizer, infinity/min/max/other-shape/native-vector claim is introduced.

Reuse the installed-basics prologue, compiler sandbox exactly once, CPU60 /
compile300, native RTS384M, JVM1G/four cores, copied-only JAR and owned cleanup
boundaries. The outer owner must bind the complete tool/resource/profile tree
and total wall/RSS/process/log budgets; markers alone are not admission.
--save-main-jstg must be present in the qualified install. Its schema1 assembled
receipt binds source/DOC/final JAR. The bounded typed graph proof is STATIC
evidence, distinct from the actual scalar/JAR comparison; no second capture
pipeline, forced worker, synthetic runtime DOC or constant-pool proof is used.
Unsupported captured shapes/refusals fail and retain the original inputs.
All compiler/native/JVM execution remains UNRUN until Root admits it.
Actual-route dependency, NOT an observed refusal: ordinary frontend -O1
-no-link still proceeds through native code generation. Pinned AArch64
CodeGen sends vector MO_FMA to vectorsNeedLlvm; this case requests neither
-fllvm nor an alternate producer. That route must qualify independently.
"""
from __future__ import annotations

import copy
import importlib.util
import json
from pathlib import Path
import re
import sys
import unittest
import zipfile

ROOT = Path(__file__).resolve().parents[2]


def _load(name, path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


evidence = _load("integer_evidence_for_compiled_simd_fma_smoke", ROOT / "tests/e2e/test_compiled_simd_integer_smoke.py")
model = _load("exact_lane_model_for_compiled_simd_fma_smoke",
    ROOT / "tests/primops/fixtures/vecfmaedge/test_vecfmaedge_scalarmodel.py")
basics, common, demo = evidence.basics, evidence.common, evidence.demo
FIXTURES = ROOT / "tests/e2e/fixtures/compiled_simd_fma_smoke"
SOURCE_SHA = "f7bd68048f0e0dcf07c00738b94e237ab907782ebe60e86810d31da214b20d09"
REFERENCE_SHA = "2f4fd3c4de66f29f3298c59ca8d1f01c6e51a98ba7357ce384a09abec716b3c8"
VEC = "vec:4:float"
OPS = ("packFloatX4#", "fmaddFloatX4#", "unpackFloatX4#")
# Original finite rows 0/8/9/3 and 2/7/11/4 of FmaExactOracle.floatInputs.
# Each row is (x,y,z) raw input, never a stored expected output.
INPUTS = (
    ((0x3F800001, 0x3F7FFFFE, 0xBF800000), (0, 0xBF800000, 0x80000000),
     (1, 0x3F000000, 1), (0x3F800000, 0x3F800000, 0x33800000)),
    ((0x3F800001, 0x3F800001, 0xBF800002), (0x80000000, 0xBF800000, 0x80000000),
     (0x007FFFFF, 0x3F800000, 1), (0x3F800001, 0x3F800000, 0x33800000)),
)


def _sources(test):
    sources = {}
    for name, sha in (("Main.hs", SOURCE_SHA), ("Reference.hs", REFERENCE_SHA)):
        path = FIXTURES / name
        test.assertTrue(path.is_file(), "missing original source: " + str(path))
        sources[name] = path.read_bytes()
        test.assertEqual(basics._sha(sources[name]), sha)
    return sources


def _expected(rows):
    if len(rows) != 4 or any(type(bits) is not int or not 0 <= bits < 2**32
            or (bits >> 23) & 255 == 255 for row in rows for bits in row):
        raise ValueError("this smoke accepts four finite Float32 triples only")
    values = tuple(model.fma_lane("Fmadd", "F", *row) for row in rows)
    if any(value is None or (value >> 23) & 255 == 255 for value in values):
        raise ValueError("nonfinite result outside this smoke's claim")
    return values


def _observations(test, stdout, rows):
    lines = stdout.split(b"\n")
    test.assertEqual(len(lines), 5)
    test.assertEqual(lines[-1], b"")
    test.assertTrue(all(re.fullmatch(rb"(?:0|[1-9][0-9]{0,9})", line) for line in lines[:-1]))
    values = tuple(map(int, lines[:-1]))
    test.assertTrue(all(0 <= value < 2**32 for value in values))
    test.assertEqual(values, _expected(rows), "raw Float32 lane/order/single rounding differs")


def _commands(cli, java, native, copied, capture):
    if not capture.is_absolute() or any(char in str(capture) for char in "\0\r\n"):
        raise ValueError("absolute capture destination required")
    commands = {
        "native_compile": [str(basics.PINNED_GHC), "+RTS", "-M384m", "-RTS", "-O1", "-mfma", "-rtsopts", "Reference.hs", "-o", str(native)],
        "installed_compile": [str(cli), "+RTS", "-M384m", "-RTS", "-O1", "--save-main-jstg", str(capture), "Main.hs"],
    }
    for index, rows in enumerate(INPUTS, 1):
        args = [str(row[operand]) for operand in range(3) for row in rows]
        commands[f"native_run_{index}"] = [str(native), "+RTS", "-M384m", "-RTS", *args]
        commands[f"java_run_{index}"] = [str(java), "-Xmx1g", "-XX:ActiveProcessorCount=4", "-jar", str(copied), *args]
    return commands


def _typed_fma(test, document, raw, definitions):
    rhs = raw["rhs"]
    test.assertEqual((rhs["kind"], rhs["update"], rhs["free"], rhs["type_reps"]), ("closure", "reentrant", [], ["lifted"]))
    test.assertEqual(len(rhs["args"]), 12)
    env, scoped, packs, fmas, unpacks = {}, set(), {}, [], []
    for index, binder in enumerate(rhs["args"]):
        test.assertTrue(common._local(binder["id"]))
        test.assertEqual(binder["reps"], ["word"])
        key = evidence._identity_key(binder["id"])
        test.assertNotIn(key, scoped)
        scoped.add(key)
        env[key] = "word", ("input", index)
    conversions = {"wordToWord32#": ("word", "word32"), "castWord32ToFloat#": ("word32", "float"),
                   "castFloatToWord32#": ("float", "word32"), "word32ToWord#": ("word32", "word")}
    body, steps = rhs["body"], 0
    while body.get("e") == "case":
        steps += 1
        test.assertLessEqual(steps, 128)
        op = body["scrut"]
        test.assertEqual(set(op), {"e", "op", "args", "result_reps"})
        test.assertEqual(op["e"], "op", "unsupported captured strict-case shape")
        test.assertEqual(set(op["op"]), {"k", "name"})
        test.assertEqual(op["op"]["k"], "primop")
        test.assertTrue(all(set(arg) == {"var"} for arg in op["args"]), "literal replaced a runtime operand")
        args = [env[evidence._identity_key(arg["var"])] for arg in op["args"]]
        name, origin = op["op"]["name"], None
        if name in conversions:
            input_rep, output_rep = conversions[name]
            expected_inputs = [input_rep]
            test.assertEqual(len(args), 1)
            origin = args[0][1]
        elif name == OPS[0]:
            expected_inputs, output_rep = ["float"] * 4, VEC
            origins = tuple(arg[1] for arg in args)
            roles = [tuple(("input", i) for i in range(start, start + 4)) for start in (0, 4, 8)]
            test.assertIn(origins, roles, "pack lane/runtime-input order differs")
            origin = "pack", roles.index(origins)
            test.assertNotIn(origin, packs)
            packs[origin] = steps
        elif name == OPS[1]:
            expected_inputs, output_rep = [VEC] * 3, VEC
            test.assertEqual([arg[1] for arg in args], [("pack", i) for i in range(3)], "FMA x/y/z roles differ")
            test.assertEqual(len(packs), 3)
            test.assertFalse(fmas)
            origin = "fma", steps
            fmas.append(origin)
        elif name == OPS[2]:
            expected_inputs, output_rep = [VEC], "float"
            test.assertEqual([arg[1] for arg in args], fmas)
            test.assertEqual(len(fmas), 1)
            unpacks.append(steps)
        else:
            raise ValueError("unsupported rawFma primitive: " + name)
        test.assertEqual([arg[0] for arg in args], expected_inputs)
        reps = [output_rep] * (4 if name == OPS[2] else 1)
        test.assertEqual(op["result_reps"], reps)
        test.assertEqual(body["binder"]["reps"], reps)
        case_key = evidence._identity_key(body["binder"]["id"])
        test.assertTrue(common._local(body["binder"]["id"]))
        test.assertNotIn(case_key, scoped)
        scoped.add(case_key)
        test.assertEqual(len(body["alts"]), 1)
        alt = body["alts"][0]
        if name == OPS[2]:
            test.assertTrue(common._same(body["alt_type"], {"t": "multi", "arity": 4}))
            test.assertEqual(alt["con"].get("c"), "data")
            cs = [c for c in document["constructors"] if common._same(c["id"], alt["con"].get("con"))]
            test.assertEqual(len(cs), 1)
            test.assertEqual((cs[0].get("unboxed"), cs[0].get("rep_arity")), ("tuple", 4))
            test.assertIs(type(cs[0]["rep_arity"]), int)
            test.assertEqual(len(alt["binders"]), 4)
            binders = alt["binders"]
        else:
            test.assertTrue(common._same(body["alt_type"], {"t": "prim", "rep": output_rep}))
            test.assertEqual((alt["con"], alt["binders"]), ({"c": "default"}, []))
            binders = [body["binder"]]
        for index, binder in enumerate(binders):
            key = evidence._identity_key(binder["id"])
            test.assertTrue(common._local(binder["id"]))
            test.assertEqual(binder["reps"], [output_rep])
            test.assertNotIn(key, env)
            if name == OPS[2]:
                test.assertNotIn(key, scoped)
                scoped.add(key)
            env[key] = output_rep, (("lane", index) if name == OPS[2] else origin)
        body = alt["rhs"]
    test.assertEqual((len(packs), len(fmas), len(unpacks)), (3, 1, 1))
    reached, refs = evidence._reachable(definitions, raw["binder"]["id"])
    counts = {name: 0 for name in OPS}
    for key in reached:
        if definitions[key].get("rhs") is not None:
            for node in evidence._expr_nodes(definitions[key]["rhs"]):
                if node.get("e") == "op" and node.get("op", {}).get("name") in counts:
                    counts[node["op"]["name"]] += 1
    test.assertEqual(counts, dict(zip(OPS, (3, 1, 1))))
    test.assertTrue({key for key, value in env.items() if value[1] is not None and value[1][0] == "lane"} <= refs)
    return {"shape": VEC, "counts": counts, "runtime_formals": [arg["id"] for arg in rhs["args"]]}


def _capture_proof(test, receipt_bytes, data, source, jar_hash, entry, link):
    test.assertLessEqual(len(receipt_bytes), 4096)
    test.assertLessEqual(len(data), 1048576)
    receipt = common._json(receipt_bytes)
    test.assertEqual(set(receipt), {"schema_version", "phase", "source_sha256", "jstg_sha256", "jar_sha256"})
    test.assertIs(type(receipt["schema_version"]), int)
    test.assertEqual((receipt["schema_version"], receipt["phase"]), (1, "assembled"))
    for field, value in (("source_sha256", basics._sha(source)), ("jstg_sha256", basics._sha(data)), ("jar_sha256", jar_hash)):
        test.assertEqual(receipt[field], value, field + " differs")
    doc = common.canonical.parse(data)
    test.assertEqual((doc.get("format"), doc.get("version"), doc.get("opt")), ("jstg", "2.2-draft", "-O1"))
    test.assertTrue(common._same(doc.get("module"), {"unit": "main", "name": "Main"}))
    test.assertTrue(common._same(doc.get("profile"), {"jstg_abi": "jstg-2.2-draft", "machine_model": "jvm64",
        "profile_id": "stable-ghc-9.14", "source_profile": "stable-ghc-9.14", "word_bits": 64}))
    test.assertIn("vec", doc["requires"])
    definitions = evidence._definitions(doc)
    raw = [row for row in common._top_entries(doc) if all(row["binder"]["id"].get(k) == v
           for k, v in {"unit": "main", "module": "Main", "name": "rawFma", "ns": "v"}.items())]
    test.assertEqual(len(raw), 1)
    test.assertEqual(raw[0]["binder"]["reps"], ["lifted"])
    selected = evidence._identity_key(raw[0]["binder"]["id"])
    reached, _ = evidence._reachable(definitions, entry["root_identity"])
    test.assertIn(selected, reached, "FMA worker is unused/dead")
    calls = [n for key in reached if definitions[key].get("rhs") is not None for n in evidence._expr_nodes(definitions[key]["rhs"])
             if n.get("e") == "app" and evidence._identity_key(n["fun"]) == selected]
    test.assertTrue(any(len(n["args"]) == 12 and all(set(a) == {"var"} for a in n["args"]) for n in calls))
    linked = {}
    test.assertLessEqual(len(link["bindings"]), 65537)
    for row in link["bindings"]:
        key = evidence._identity_key(row["id"])
        test.assertNotIn(key, linked)
        linked[key] = row
    row = linked[selected]
    test.assertEqual((row.get("kind"), row.get("arity"), row.get("arg_reps"), row.get("result_reps")),
                     ("function", 12, ["word"] * 12, ["lifted"]))
    test.assertIs(type(row["arity"]), int)
    test.assertTrue(common._ordinal(row["label"]))
    pending, visited = [evidence._identity_key(entry["root_identity"])], set()
    while pending:
        key = pending.pop()
        if key in visited or key not in linked:
            continue
        visited.add(key)
        test.assertNotEqual(linked[key].get("kind"), "refused")
        pending.extend(evidence._identity_key(ref) for ref in linked[key]["refs"])
    test.assertIn(selected, visited, "FMA worker absent from actual link reachability")
    return {"status": "STATIC_TYPED_PROOF", "receipt": receipt, "worker": raw[0]["binder"]["id"],
        "label": row["label"], "dataflow": _typed_fma(test, doc, raw[0], definitions),
        "claim": "assembled source/DOC/JAR-bound typed dataflow and static reachability; actual execution checked separately"}


def _read_capture(test, capture, source, jar, entry):
    test.assertTrue(capture.is_dir() and not capture.is_symlink())
    test.assertEqual({p.name for p in capture.iterdir()}, {"Main.jstg.json", "receipt.json"})
    for name, cap in (("Main.jstg.json", 1048576), ("receipt.json", 4096)):
        path = capture / name
        test.assertTrue(path.is_file() and not path.is_symlink())
        test.assertLessEqual(path.stat().st_size, cap)
    with zipfile.ZipFile(jar) as archive:
        link = common._json(archive.read("hs/main/Main.link.json"))
    return _capture_proof(test, (capture / "receipt.json").read_bytes(), (capture / "Main.jstg.json").read_bytes(),
                          source, basics._sha(jar.read_bytes()), entry, link)


def _run_case(test):
    sources = _sources(test)
    pro = basics._prologue(test, "compiled-simd-fma")
    work = {name: demo.fresh_work(test, "compiled-simd-fma-" + name + "-") for name in ("native", "installed", "copy", "native-home")}
    for directory, name in (("native", "Reference.hs"), ("installed", "Main.hs")):
        (work[directory] / name).write_bytes(sources[name])
    native, jar, copied, capture = work["native"] / "reference", work["installed"] / "Main.jar", work["copy"] / "fma-smoke.jar", work["installed"] / "capture"
    test.assertFalse(capture.exists() or capture.is_symlink())
    commands = _commands(pro.cli, pro.java, native, copied, capture)
    files = basics._stable_files(pro) | {"fma_test": Path(__file__), "integer_evidence": Path(evidence.__file__), "exact_model": Path(model.__file__),
        "basics_helper": Path(basics.__file__), "demo_helper": Path(demo.__file__), "lease_helper": Path(basics.plan_mvp.__file__),
        "sandbox_helper": Path(common.jvm_sandbox.__file__), "procgroup_helper": ROOT / "scripts/procgroup.py", "env_helper": ROOT / "scripts/agent_env.py",
        "canonical_helper": Path(common.canonical.__file__), "entry_helper": ROOT / "tests/e2e/test_native_cli_opt_level.py",
        "native_ghc": basics.PINNED_GHC, "sandbox_exec": Path(common.jvm_sandbox.SANDBOX_EXEC), "cpu_shell": Path("/bin/sh"), "probe_sleep": Path("/bin/sleep"),
        "original_vector": FIXTURES / "Main.hs", "original_reference": FIXTURES / "Reference.hs",
        "vector_source": work["installed"] / "Main.hs", "scalar_source": work["native"] / "Reference.hs"}
    bindings = basics._record_inputs(test, pro.logdir, files=files, commands=commands)
    record = dict(programs=1, shape="FloatX4#", primitive="fmaddFloatX4#", scope="finite input/result raw bits only",
                  input_sets=INPUTS, native_compile="UNRUN", native_runs=[], installed_compile="UNRUN", jar_attempts=0, jar_runs=[], capture="UNSATISFIED")
    record["actual_route_dependency"] = "ordinary -O1 -no-link/AArch64 vector-FMA backend completion unqualified; no alternate producer or -fllvm requested"
    try:
        record["native_compile"] = "HELPER_INVOKED"
        compiled = basics._compile(test, pro, "reference-compile", commands["native_compile"], work["native"])
        demo.retain_build(pro.logdir, "reference", work["native"] / "Reference.hs", native)
        record["native_compile"] = dict(returncode=compiled.returncode)
        test.assertEqual(compiled.returncode, 0)
        test.assertTrue(native.is_file())
        outputs = []
        for index, rows in enumerate(INPUTS, 1):
            print(f"[compiled-fma] scalar reference {index}: starting", flush=True)
            observation = dict(state="HELPER_INVOKED", input_set=index)
            record["native_runs"].append(observation)
            result = common._run_native_oracle(test, pro.logdir / f"reference-run-{index}", commands[f"native_run_{index}"], native, work["native-home"])
            observation.update(state="RETURNED", status=result.status, ended=result.ended, stdout_sha256=basics._sha(result.stdout), stderr_sha256=basics._sha(result.stderr))
            test.assertIsNone(result.ended)
            test.assertEqual((result.status, result.stderr), (0, b""))
            _observations(test, result.stdout, rows)
            outputs.append(result.stdout)
        test.assertNotEqual(outputs[0], outputs[1], "constant-output artifact would not exercise runtime inputs")
        record["installed_compile"] = "HELPER_INVOKED"
        compiled = basics._compile(test, pro, "installed-compile", commands["installed_compile"], work["installed"])
        demo.retain_build(pro.logdir, "vector", work["installed"] / "Main.hs", jar)
        demo.retain_build(pro.logdir, "capture", capture / "Main.jstg.json", capture / "receipt.json")
        record["installed_compile"] = dict(returncode=compiled.returncode)
        test.assertEqual(compiled.returncode, 0, "retain original vector source/refusal; no alternate producer fallback")
        test.assertEqual((compiled.stdout, compiled.stderr), (b"Compiling Main.hs\nLinking Main.jar\n", b""))
        test.assertTrue(jar.is_file())
        record["entry"] = evidence._entry_evidence(test, jar)
        record["jar_sha256"] = basics._sha(jar.read_bytes())
        record["capture"] = _read_capture(test, capture, sources["Main.hs"], jar, record["entry"])
        captured = {name: basics._file_binding(capture / name) for name in ("Main.jstg.json", "receipt.json")}
        basics._place_only_jar(test, pro, jar, copied)
        common.shared._check_process_probe(test, copied.name, work["copy"], pro.env)
        for index, rows in enumerate(INPUTS, 1):
            before_tmp, before_home = demo.snapshot_tree(pro.tmp), demo.snapshot_tree(pro.home)
            print(f"[compiled-fma] copied-only JAR {index}: starting", flush=True)
            record["jar_attempts"] += 1
            result = basics._run_jar(test, pro, f"copied-jar-{index}", commands[f"java_run_{index}"], work["copy"])
            record["jar_runs"].append(dict(input_set=index, returncode=result.returncode, stdout_sha256=basics._sha(result.stdout), stderr_sha256=basics._sha(result.stderr)))
            test.assertEqual((result.returncode, result.stderr), (0, b""))
            _observations(test, result.stdout, rows)
            test.assertEqual(result.stdout, outputs[index - 1])
            test.assertEqual(demo.without_jvm_admin(demo.snapshot_tree(pro.tmp) - before_tmp), [])
            test.assertEqual(demo.snapshot_tree(pro.home) - before_home, set())
            ok, pids = demo.pgrep_marker(copied.name)
            test.assertTrue(ok)
            test.assertEqual(pids, [])
            test.assertEqual(list(work["copy"].iterdir()), [copied])
            test.assertEqual(basics._sha(copied.read_bytes()), record["jar_sha256"])
            test.assertEqual(basics._sha(jar.read_bytes()), record["jar_sha256"])
            test.assertFalse(any(Path(p).name.startswith(demo.NATIVE_DIR_STEM) for p in demo.snapshot_tree(pro.tmp)))
        basics._assert_file_bindings(test, captured)
        record["scalar_jar_comparison"] = "PASS"
    finally:
        (pro.logdir / "fma-smoke.json").write_text(json.dumps(record, sort_keys=True, indent=2) + "\n")
        basics._assert_file_bindings(test, bindings)


class CompiledSimdFmaSmoke(unittest.TestCase):
    def test_float_x4_fmadd(self):
        _run_case(self)


def _synthetic_capture():
    """Partial test-local graph, not FullValidation, class or runtime evidence."""
    def ident(name, module=None):
        base = {"entity": "binding", "name": name, "ns": "v"}
        return base | ({"unit": "main", "module": module} if module else {"ord": 0})
    def var(name):
        return {"var": ident(name)}
    def binder(name, reps):
        return {"id": ident(name), "reps": reps}
    def closure(args, body):
        return {"kind": "closure", "update": "reentrant", "ccs": "dont-care", "free": [], "args": args,
                "body": body, "type_reps": ["lifted"]}
    tuple_id = {"entity": "constructor", "unit": "ghc-prim", "module": "GHC.Prim", "name": "Tuple4#", "ns": "d"}
    steps = []
    for i in range(12):
        steps += [("wordToWord32#", [var(f"input{i}")], ["word32"], f"w32_{i}"),
                  ("castWord32ToFloat#", [var(f"w32_{i}")], ["float"], f"f_{i}")]
    for role in range(3):
        steps.append((OPS[0], [var(f"f_{i}") for i in range(role * 4, role * 4 + 4)], [VEC], f"pack{role}"))
    steps += [(OPS[1], [var(f"pack{i}") for i in range(3)], [VEC], "fused"),
              (OPS[2], [var("fused")], ["float"] * 4, "tuple")]
    body = {"e": "app", "fun": ident("observe", "Observer"), "args": [var(f"lane{i}") for i in range(4)]}
    for name, args, reps, result in reversed(steps):
        unpack = name == OPS[2]
        body = {"e": "case", "scrut": {"e": "op", "op": {"k": "primop", "name": name}, "args": args, "result_reps": reps},
            "binder": binder(result, reps), "alt_type": {"t": "multi", "arity": 4} if unpack else {"t": "prim", "rep": reps[0]},
            "alts": [{"con": {"c": "data", "con": tuple_id} if unpack else {"c": "default"},
                      "binders": [binder(f"lane{i}", ["float"]) for i in range(4)] if unpack else [], "rhs": body}]}
    raw_id, root_id = ident("rawFma", "Main"), ident("main", ":Main")
    args = [binder(f"input{i}", ["word"]) for i in range(12)]
    raw = {"binder": {"id": raw_id, "reps": ["lifted"], "exported": False}, "rhs": closure(args, body)}
    root = {"binder": {"id": root_id, "reps": ["lifted"], "exported": True},
            "rhs": closure([], {"e": "app", "fun": raw_id, "args": [var(f"runtime{i}") for i in range(12)]})}
    document = {"format": "jstg", "version": "2.2-draft", "module": {"unit": "main", "name": "Main"}, "opt": "-O1",
        "profile": {"jstg_abi": "jstg-2.2-draft", "machine_model": "jvm64", "profile_id": "stable-ghc-9.14",
                    "source_profile": "stable-ghc-9.14", "word_bits": 64}, "requires": ["vec"],
        "bindings": [{"kind": "bind", "rec": False, "binds": [row]} for row in (root, raw)],
        "constructors": [{"id": tuple_id, "unboxed": "tuple", "rep_arity": 4}]}
    link = {"bindings": [{"id": raw_id, "kind": "function", "arity": 12, "arg_reps": ["word"] * 12,
                          "result_reps": ["lifted"], "label": 7, "refs": []}, {"id": root_id, "kind": "caf", "label": 0, "refs": [raw_id]}]}
    return document, {"root_identity": root_id}, link


def _synthetic_bytes(document):
    data = common.canonical.render(document)
    receipt = {"schema_version": 1, "phase": "assembled", "source_sha256": SOURCE_SHA,
               "jstg_sha256": basics._sha(data), "jar_sha256": "a" * 64}
    return json.dumps(receipt).encode(), data


class PureFmaSmoke(unittest.TestCase):
    def test_original_sources_and_exact_imports(self):
        sources = _sources(self)
        self.assertIn(b"import GHC.Prim (fmaddFloatX4#)", sources["Main.hs"])
        self.assertIn(b"{-# NOINLINE rawFma #-}", sources["Main.hs"])
        self.assertIn(b"fmaddFloat#", sources["Reference.hs"])
        self.assertNotIn(b"FloatX4", sources["Reference.hs"])

    def test_finite_single_rounding_and_signed_zero_pins(self):
        self.assertEqual(_expected(INPUTS[0]), (0xA8800000, 0x80000000, 2, 0x3F800000))
        self.assertEqual(_expected(INPUTS[1]), (0x28800000, 0, 0x00800000, 0x3F800002))
        for rows in INPUTS:
            x, y, z = rows[0]
            xs, _, xv = model._fp_decode(x, "F")
            ys, _, yv = model._fp_decode(y, "F")
            product = model._fp_round_rne((-1 if xs ^ ys else 1) * xv * yv, "F")
            separate = model.fma_lane("Fmadd", "F", product, 0x3F800000, z)
            self.assertNotEqual(separate, _expected(rows)[0], "unfused mutant must discriminate")
            self.assertNotEqual(model.fma_lane("Fmadd", "F", z, y, x), _expected(rows)[0],
                                "moving the addend into the product must discriminate")
        with self.assertRaises(ValueError):
            _expected(((0x7FC12345, 0, 0),) * 4)

    def test_raw_observations_and_constant_artifact_refusal(self):
        first = b"".join(str(value).encode() + b"\n" for value in _expected(INPUTS[0]))
        _observations(self, first, INPUTS[0])
        for mutated in (first[:-1], first.replace(b"\n", b"\r\n"), first + b"0\n", first.replace(b"2147483648", b"0")):
            with self.assertRaises(AssertionError):
                _observations(self, mutated, INPUTS[0])
        with self.assertRaises(AssertionError):
            _observations(self, first, INPUTS[1])

    def test_commands_use_scalar_fma_and_same_runtime_inputs(self):
        commands = _commands(Path("/cli"), Path("/jdk/java"), Path("/native"), Path("/copy/main.jar"), Path("/owned/capture"))
        self.assertIn("-mfma", commands["native_compile"])
        self.assertNotIn("Main.hs", commands["native_compile"])
        self.assertEqual(commands["installed_compile"][-3:], ["--save-main-jstg", "/owned/capture", "Main.hs"])
        for index in (1, 2):
            self.assertEqual(commands[f"native_run_{index}"][-12:], commands[f"java_run_{index}"][-12:])
        self.assertNotEqual(commands["java_run_1"][-12:], commands["java_run_2"][-12:])

    def test_capture_positive_and_receipt_refusals(self):
        document, entry, link = _synthetic_capture()
        receipt, data = _synthetic_bytes(document)
        source = _sources(self)["Main.hs"]
        proof = _capture_proof(self, receipt, data, source, "a" * 64, entry, link)
        self.assertEqual(proof["status"], "STATIC_TYPED_PROOF")
        self.assertEqual(proof["dataflow"]["counts"], dict(zip(OPS, (3, 1, 1))))
        for key, value in (("schema_version", True), ("phase", "published"), ("source_sha256", "b" * 64),
                           ("jstg_sha256", "b" * 64), ("jar_sha256", "b" * 64)):
            mutated = json.loads(receipt)
            mutated[key] = value
            with self.subTest(key=key), self.assertRaises(AssertionError):
                _capture_proof(self, json.dumps(mutated).encode(), data, source, "a" * 64, entry, link)
        with self.assertRaises(AssertionError):
            _capture_proof(self, receipt, data, source + b"\n", "a" * 64, entry, link)
        changed = json.loads(receipt)
        changed["jstg_sha256"] = basics._sha(data + b" ")
        with self.assertRaises(ValueError):
            _capture_proof(self, json.dumps(changed).encode(), data + b" ", source, "a" * 64, entry, link)

    def test_typed_dataflow_shape_role_and_dead_ops_refusals(self):
        original, entry, link = _synthetic_capture()
        source = _sources(self)["Main.hs"]
        def refused(document, links=link):
            receipt, data = _synthetic_bytes(document)
            with self.assertRaises((AssertionError, ValueError, KeyError)):
                _capture_proof(self, receipt, data, source, "a" * 64, entry, links)
        def cases(document):
            current = document["bindings"][1]["binds"][0]["rhs"]["body"]
            values = []
            while current.get("e") == "case":
                values.append(current)
                current = current["alts"][0]["rhs"]
            return values
        mutated = copy.deepcopy(original)
        cases(mutated)[-2]["scrut"]["op"]["name"] = "plusFloatX4#"
        refused(mutated)  # scalar/vector multiply plus add cannot replace fused operation
        mutated = copy.deepcopy(original)
        cases(mutated)[-2]["scrut"]["args"].reverse()
        refused(mutated)  # addend moved to product position, not harmless x/y commutation
        mutated = copy.deepcopy(original)
        cases(mutated)[24]["scrut"]["args"].reverse()
        refused(mutated)
        mutated = copy.deepcopy(original)
        cases(mutated)[-2]["scrut"]["result_reps"] = ["vec:4:double"]
        refused(mutated)
        mutated = copy.deepcopy(original)
        cases(mutated)[-1]["alts"][0]["rhs"]["args"].pop()
        refused(mutated)
        mutated = copy.deepcopy(original)
        mutated["bindings"][0]["binds"][0]["rhs"]["body"] = {"e": "lit", "lit": {"l": "number", "type": "word", "value": "0"}}
        refused(mutated)
        changed_link = copy.deepcopy(link)
        changed_link["bindings"][0]["id"]["ord"] = 0
        refused(original, changed_link)


if __name__ == "__main__":
    unittest.main()
