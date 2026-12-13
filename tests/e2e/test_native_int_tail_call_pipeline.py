# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""One original tail-call program through fresh native and automatic native CLI.

The original fixture is loaded, hash-bound, and staged unchanged. No generated
worker/method name or native stdout is prescribed. A fresh pinned -O1 capture
must actually contain the ADR29 arithmetic DEFAULT -> saturated own App, with
its separate quotInt# leaf; a missing shape fails rather than using a substitute.
The caller is Haskell-lowered and the quotient leaf remains Java-lowered.

Receipt/doc/link/class bindings, exact v1.5 21-op/23-expanded-unit plan, recorded
entry/runMainIO reachability, and real caller bytecode's Info-label/next/CONTINUE
transfer are checked. Existing javap method extraction is reused, not a class
parser. Final Codegen context validation is a production prerequisite, not a
new metadata field invented here. One copied plain JAR runs twice against the
independent fresh native 12 rows under existing sandbox/process/cleanup caps.

Pure controls use partial synthetic documents/fake class bytes and planted
javap text: they prove evidence checks only. They never qualify source, JVM
behavior or a final Codegen context. Missing lease/CLI is loud NOT ACCEPTANCE.
All compiled execution remains UNRUN while the resource HOLD is in force.
"""
from __future__ import annotations

import copy
import importlib.util
import io
import json
import os
import re
import shutil
import sys
import unittest
import uuid
import zipfile
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]


def _load(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


tree = _load("case_tree_helpers_for_int_tail_call", ROOT / "tests/e2e/test_native_int_case_tree_pipeline.py")
inspection = _load("method_inspection_for_int_tail_call", ROOT / "tests/e2e/test_execution.py")
shared, demo, plan_mvp, jvm_sandbox = tree.shared, tree.demo, tree.plan_mvp, tree.jvm_sandbox
_same, _identity, _local, _ordinal = tree._same, tree._identity, tree._local, tree._ordinal
_sha, _json, _observations = tree._sha, tree._json, tree._observations
_file_binding, _assert_file_bindings = tree._file_binding, tree._assert_file_bindings
_limited, _check_process_probe = tree._limited, tree._check_process_probe
PINNED_GHC, PINNED_GHC_SHA256 = tree.PINNED_GHC, tree.PINNED_GHC_SHA256
PLAN_PATH, RECEIPT_PATH, DOC_PATH = tree.PLAN_PATH, tree.RECEIPT_PATH, tree.DOC_PATH
ENTRY_PATH, EXPECTED_ENTRY = tree.ENTRY_PATH, tree.EXPECTED_ENTRY
FIXTURE = "native-hs/plan/fixtures/plan-int-tail-call/tail/Main.hs"
FIXTURE_SHA256 = "d3c82f010959241b9715af02114b8f92c30a41ab8a31cb989b420afc7f909f88"
LABEL, CORPUS_COUNT, COMPILE_TIMEOUT = "int-tail-call", 1, 300


def _installed_prefix(executable: Path) -> Path:
    # Exact two layouts from InstalledResources.selectInstallHome; no ambient
    # home override or arbitrary directory guessing is used by this test.
    if executable.parent.name == "bin":
        return executable.parent.parent
    if executable.parent.name == "ghc-jvm" and executable.parent.parent.name == "libexec":
        return executable.parent.parent.parent
    raise ValueError("native command does not have an installed resource layout")


def _function(entry: dict, module: dict):
    binder, rhs = entry.get("binder"), entry.get("rhs")
    if (not isinstance(binder, dict) or set(binder) != {"id", "reps", "exported"}
            or not _identity(binder.get("id")) or binder["reps"] != ["lifted"]
            or type(binder["exported"]) is not bool
            or binder["id"].get("unit") != module.get("unit")
            or binder["id"].get("module") != module.get("name")):
        raise ValueError("not an exact qualified own lifted top")
    if (not isinstance(rhs, dict) or set(rhs) != {"kind", "update", "ccs", "free", "args", "body", "type_reps"}
            or rhs.get("kind") != "closure" or rhs.get("update") != "reentrant"
            or rhs.get("ccs") not in ("current", "dont-care", "caf", "singleton")
            or rhs.get("free") != [] or rhs.get("type_reps") != ["int"]):
        raise ValueError("not a closed reentrant Int function")
    args = rhs.get("args")
    if (not isinstance(args, list) or len(args) != 1 or not isinstance(args[0], dict)
            or set(args[0]) != {"id", "reps"} or args[0]["reps"] != ["int"]
            or not _local(args[0]["id"])):
        raise ValueError("function must have one exact ordinal Int formal")
    return binder["id"], args[0]["id"], rhs["body"]


def _op(name: str, formal: dict, literal: str):
    return {"e": "op", "op": {"k": "primop", "name": name},
            "args": [{"var": formal}, {"lit": {"l": "number", "type": "int", "value": literal}}],
            "result_reps": ["int"]}


def _pairs(document: dict) -> list[tuple[dict, dict]]:
    entries = tree._top_entries(document)
    eligible = []
    for group in document["bindings"]:
        if (group.get("kind") == "bind" and group.get("rec") is False
                and len(group["binds"]) == 1):
            eligible.extend(group["binds"])
    matches = []
    for entry in eligible:
        try:
            caller, formal, body = _function(entry, document["module"])
            if (not isinstance(body, dict) or set(body) != {"e", "scrut", "binder", "alt_type", "alts"}
                    or body["e"] != "case" or not _same(body["scrut"], _op("+#", formal, "2"))
                    or not _same(body["alt_type"], {"t": "prim", "rep": "int"})):
                continue
            binder, alternatives = body["binder"], body["alts"]
            if (not isinstance(binder, dict) or set(binder) != {"id", "reps"}
                    or binder["reps"] != ["int"] or not _local(binder["id"])
                    or _same(binder["id"], formal) or not isinstance(alternatives, list)
                    or len(alternatives) != 1):
                continue
            alt = alternatives[0]
            if (not isinstance(alt, dict) or set(alt) != {"con", "binders", "rhs"}
                    or not _same(alt["con"], {"c": "default"}) or alt["binders"] != []):
                continue
            app = alt["rhs"]
            if (not isinstance(app, dict) or set(app) != {"e", "fun", "args"} or app["e"] != "app"
                    or not _identity(app["fun"]) or _same(app["fun"], caller)
                    or not _same(app["args"], [{"var": binder["id"]}])):
                continue
            callees = [e for e in entries if _same(e["binder"]["id"], app["fun"])]
            if len(callees) != 1 or not any(e is callees[0] for e in eligible):
                continue
            callee, own_formal, leaf = _function(callees[0], document["module"])
            if _same(leaf, _op("quotInt#", own_formal, "3")):
                matches.append((caller, callee))
        except (ValueError, KeyError, TypeError):
            continue
    return matches


def _expected_code(target: dict) -> list[dict]:
    field = {"op": "getfield", "owner": "ghcjvm/rts/Fiber", "name": "w", "descriptor": "[J"}
    def op(opcode, **fields):
        return {"op": opcode, **fields}
    return [op("label", name="entry", initialized=[0, 1]),
            op("aload", slot=1), field, op("ldc_int", value=0), op("laload"), op("lstore", slot=2),
            op("lload", slot=2), op("ldc_long", value="2"), op("ladd"), op("lstore", slot=4),
            op("aload", slot=1), field, op("ldc_int", value=0), op("lload", slot=4), op("lastore"),
            op("aload", slot=1), op("aload", slot=0), op("get_own_info", target=target),
            op("put_next"), op("ldc_int", value=0), op("ireturn")]


def _reachable(document: dict, root: dict) -> set[str]:
    entries, pending, visited = tree._top_entries(document), [root], set()
    while pending:
        identity = pending.pop()
        key = json.dumps(identity, sort_keys=True)
        if key in visited:
            continue
        visited.add(key)
        if len(visited) > 65537:
            raise ValueError("reachable top bound")
        hits = [e for e in entries if _same(e["binder"]["id"], identity)]
        if len(hits) != 1:
            raise ValueError("ambiguous/missing reachable top")
        values = [hits[0].get("rhs")]
        while values:
            value = values.pop()
            if isinstance(value, list):
                values.extend(value)
            elif isinstance(value, dict):
                for field in ("fun", "var"):
                    candidate = value.get(field)
                    if isinstance(candidate, dict) and any(_same(candidate, e["binder"]["id"]) for e in entries):
                        pending.append(candidate)
                values.extend(value.values())
    return visited


def _check_receipt(test: unittest.TestCase, jar, source: bytes) -> dict:
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        test.assertEqual(len(names), len(set(names)), "duplicate archive entry")
        for path in (PLAN_PATH, RECEIPT_PATH, DOC_PATH):
            test.assertEqual(names.count(path), 1, f"missing {path}; ordinary fallback is not acceptance")
        receipt_bytes, plan_bytes, doc_bytes = archive.read(RECEIPT_PATH), archive.read(PLAN_PATH), archive.read(DOC_PATH)
        receipt = _json(receipt_bytes)
        plan, document = _json(plan_bytes), _json(doc_bytes)
        test.assertEqual(set(receipt), shared.RECEIPT_KEYS)
        test.assertEqual(set(plan), shared.PLAN_KEYS)
        test.assertIs(type(receipt["plan_receipt_schema"]), int)
        test.assertEqual(receipt["plan_receipt_schema"], 1)
        test.assertIs(type(plan["plan_schema"]), int)
        test.assertEqual(plan["plan_schema"], 1)
        test.assertEqual(plan["profile"], "mplan-blockInt-v1")
        test.assertEqual(plan["descriptor"], "(Lghcjvm/rts/Fiber;)I")
        test.assertEqual(document.get("format"), "jstg")
        test.assertEqual(document.get("version"), "2.2-draft")
        test.assertTrue(_same(document.get("module"), {"unit": "main", "name": "Main"}))
        pairs = _pairs(document)
        test.assertEqual(len(pairs), 1, "fresh document needs one original DEFAULT/App/quot3 pair")
        caller, callee = pairs[0]
        worker = {key: caller[key] for key in shared.WORKER_KEYS}
        test.assertEqual(set(plan["worker"]), shared.WORKER_KEYS)
        test.assertTrue(_same(plan["worker"], worker))
        test.assertTrue(_same(receipt["worker"], worker))
        entries = tree._top_entries(document)
        for identity in (caller, callee):
            test.assertEqual(sum(_same(e["binder"]["id"], identity) for e in entries), 1)
        test.assertEqual(sum(all(_same(e["binder"]["id"].get(k), worker[k]) for k in shared.WORKER_KEYS)
                             for e in entries), 1, "caller four-field selection is ambiguous")
        admission = plan["admission"]
        test.assertEqual(set(admission), shared.ADMISSION_KEYS)
        test.assertEqual(admission["gate"], "native-plan-v1.5")
        test.assertTrue(_same(admission["worker"], worker))
        for site in (plan, admission):
            test.assertEqual(site["source_sha256"], _sha(source))
            test.assertEqual(site["doc_sha256"], _sha(doc_bytes))
        test.assertEqual(receipt["source_sha256"], _sha(source))
        test.assertEqual(receipt["plan_sha256"], _sha(plan_bytes))
        method = plan["method"]
        test.assertEqual(set(method), {"owner", "name"})
        owner, name = method["owner"], method["name"]
        test.assertIsInstance(owner, str)
        test.assertTrue(owner.startswith("hs/") and "." not in owner and "\\" not in owner
                        and all(part not in ("", ".", "..") for part in owner.split("/")))
        test.assertRegex(name, r"^b(?:0|[1-9][0-9]*)$")
        test.assertLessEqual(len(name), 11)
        test.assertLessEqual(int(name[1:]), 2147483647)
        emitted, link_path = owner + ".class", owner + ".link.json"
        test.assertEqual(receipt["emitted_class"], emitted)
        test.assertEqual(names.count(emitted), 1)
        test.assertEqual(names.count(link_path), 1)
        test.assertEqual(receipt["class_sha256"], _sha(archive.read(emitted)))
        link_bytes = archive.read(link_path)
        link = _json(link_bytes)
        test.assertEqual(link.get("format"), "ghc-jvm-link")
        test.assertIs(type(link.get("version")), int)
        test.assertEqual(link["version"], 3)
        test.assertEqual(link.get("rts_abi"), "ghc-jvm-rts-0.4-draft")
        test.assertEqual((link.get("unit"), link.get("module"), link.get("class")), ("main", "Main", owner))
        bound = []
        for identity in (caller, callee):
            selected = [b for b in link["bindings"] if _same(b.get("id"), identity)]
            test.assertEqual(len(selected), 1, "link must preserve one full identity, including ord presence")
            binding = selected[0]
            test.assertEqual(binding.get("kind"), "function")
            test.assertNotIn("refusal", binding)
            test.assertTrue(_ordinal(binding.get("label")))
            test.assertIs(type(binding.get("arity")), int)
            test.assertEqual(binding["arity"], 1)
            test.assertTrue(_same(binding.get("arg_reps"), ["int"]))
            test.assertTrue(_same(binding.get("result_reps"), ["int"]))
            bound.append(binding)
        test.assertEqual("b" + str(bound[0]["label"]), name)
        test.assertNotEqual(bound[0]["label"], bound[1]["label"])
        test.assertTrue(any(_same(ref, callee) for ref in bound[0].get("refs", [])), "link lost caller-to-callee reference")
        target = {"identity": callee, "method": {"owner": owner, "name": "b" + str(bound[1]["label"])},
                  "class_entry": emitted}
        for field, expected in (
            ("limits", {"max_slots": 16, "max_instructions": 64, "max_labels": 16}),
            ("reserved", [{"slot": 0, "cat": 1, "type": "ref", "role": "receiver"},
                          {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"}]),
            ("slots", [{"start": n, "cat": 2, "type": "long"} for n in (2, 4)]),
            ("regions", []), ("source_meta", {}), ("code", _expected_code(target)),
        ):
            test.assertTrue(_same(plan.get(field), expected), f"exact v1.5 {field} differs")
        test.assertEqual(len(plan["code"]), 21)
        test.assertEqual(sum(3 if op["op"] == "get_own_info" else 1 for op in plan["code"]), 23)
        entry = tree._check_entry(test, archive, names, document)
        reachable = _reachable(document, tree.ENTRY_ID)
        for identity in (caller, callee):
            test.assertIn(json.dumps(identity, sort_keys=True), reachable, "selected pair is unreachable from recorded entry")
        return {"identity": caller, "callee_identity": callee, "method": method, "target": target,
                "linked_bindings": bound, "link_sha256": _sha(link_bytes),
                "doc_sha256": _sha(doc_bytes), "source_sha256": _sha(source),
                "plan_sha256": _sha(plan_bytes), "receipt_sha256": _sha(receipt_bytes),
                "class_sha256": receipt["class_sha256"], **entry}


def _instructions(listing: str, method: str) -> list[tuple[str, str]]:
    methods = inspection.methods(listing)
    if method not in methods or not methods[method]:
        raise ValueError("actual recorded method absent in javap listing")
    result = []
    for line in methods[method]:
        match = re.fullmatch(r"\d+:\s+([a-z0-9_]+)(?:\s+(.*))?", line)
        if not match:
            raise ValueError("unexpected instruction listing")
        result.append((match[1], match[2] or ""))
    return result


def _constant(instruction: tuple[str, str], *, long=False) -> int:
    op, operand = instruction
    if long and op in ("lconst_0", "lconst_1"):
        return int(op[-1])
    if not long and re.fullmatch(r"iconst_[0-5]", op):
        return int(op[-1])
    if not long and op == "iconst_m1":
        return -1
    if not long and op in ("bipush", "sipush") and re.fullmatch(r"-?[0-9]+", operand):
        return int(operand)
    match = re.fullmatch(r"#[0-9]+\s+// (long|int) (-?[0-9]+)(l)?", operand)
    if match and op in (("ldc2_w",) if long else ("ldc", "ldc_w")) and match[1] == ("long" if long else "int"):
        return int(match[2])
    raise ValueError("unexpected numeric constant instruction")


def _check_bytecode(test, listing: str, attribution: dict) -> None:
    owner, name = attribution["method"]["owner"], attribution["method"]["name"]
    for recorded in (name, attribution["target"]["method"]["name"]):
        signature = (r"(?m)^  private int " + re.escape(recorded)
                     + r"\(ghcjvm\.rts\.Fiber\);\n\s+descriptor: \(Lghcjvm/rts/Fiber;\)I$")
        test.assertEqual(len(re.findall(signature, listing)), 1, "recorded method must be the actual instance (Fiber)I")
    code = _instructions(listing, name)
    test.assertEqual(len(code), 22, "21 serialized ops include one label and a three-instruction ownInfo macro")
    expected = {0: ("aload", 1), 4: ("lstore", 2), 5: ("lload", 2), 8: ("lstore", 4),
                9: ("aload", 1), 12: ("lload", 4), 14: ("aload", 1), 15: ("aload", 0)}
    for position, (op, slot) in expected.items():
        test.assertIn(code[position], [(op + "_" + str(slot), ""), (op, str(slot))])
    for position in (1, 10):
        test.assertEqual(code[position][0], "getfield")
        test.assertRegex(code[position][1], r"^#[0-9]+\s+// Field ghcjvm/rts/Fiber\.w:\[J$")
    for position in (2, 11, 20):
        test.assertEqual(_constant(code[position]), 0)
    test.assertEqual(_constant(code[6], long=True), 2)
    for position, op in ((3, "laload"), (7, "ladd"), (13, "lastore"), (18, "aaload"), (21, "ireturn")):
        test.assertEqual(code[position], (op, ""))
    test.assertEqual(code[16][0], "getfield")
    test.assertRegex(code[16][1], r"^#[0-9]+\s+// Field (?:" + re.escape(owner) + r"\.)?infos:\[Lghcjvm/rts/Info;$")
    test.assertEqual(_constant(code[17]), attribution["linked_bindings"][1]["label"])
    test.assertEqual(code[19][0], "putfield")
    test.assertRegex(code[19][1], r"^#[0-9]+\s+// Field ghcjvm/rts/Fiber\.next:Lghcjvm/rts/Info;$")
    _instructions(listing, attribution["target"]["method"]["name"])


def _inspect_class(test, jar, attribution, javap, logdir, env):
    argv = [str(javap), "-c", "-p", "-s", "-classpath", str(jar), attribution["method"]["owner"].replace("/", ".")]
    result = demo.run_child(test, logdir, f"{LABEL}-emitted-method", _limited(argv), jar.parent, 60, env)
    test.assertEqual(result.returncode, 0, "bound JDK method inspection failed")
    test.assertEqual(result.stderr, b"", "method inspection stderr must be empty")
    listing = result.stdout.decode("utf-8", errors="strict")
    _check_bytecode(test, listing, attribution)
    return {"argv": argv, "effective_argv": _limited(argv), "listing_sha256": _sha(result.stdout)}


def _run_case(test: unittest.TestCase) -> None:
    fixture = ROOT / FIXTURE
    test.assertTrue(fixture.is_file(),
                    f"required fresh source fixture is not integrated: {FIXTURE}; no cached substitute")
    source = fixture.read_bytes()
    test.assertEqual(_sha(source), FIXTURE_SHA256, "original committed fixture changed; no substitute")
    cli = plan_mvp.need_leased(test)
    cli_found = shutil.which(cli) or cli
    cli_candidate = Path(cli_found)
    test.assertTrue(cli_candidate.is_file(), f"installed native CLI is absent: {cli_candidate}")
    cli_path = cli_candidate.resolve(strict=True)
    test.assertTrue(cli_path.is_file() and os.access(cli_path, os.X_OK),
                    f"installed native CLI is not executable: {cli_path}")
    with cli_path.open("rb") as handle:
        test.assertIn(handle.read(4), (b"\xcf\xfa\xed\xfe", b"\xfe\xed\xfa\xcf", b"\x7fELF"),
                      "installed command is not the admitted native executable")
    cli = str(cli_path)
    test.assertTrue(PINNED_GHC.is_file(), f"pinned native GHC is absent: {PINNED_GHC}")
    test.assertEqual(_sha(PINNED_GHC.read_bytes()), PINNED_GHC_SHA256,
                     "pinned native GHC hash changed")
    java = demo.resolve_java()
    java_found = shutil.which(java) or java
    java_path = str(Path(java_found).resolve(strict=True))
    test.assertEqual(source.count(b"{-# NOINLINE "), 2,
                     f"{LABEL}: fixture must preserve both original caller and callee")
    logdir = demo.case_log(test)
    native_work = demo.fresh_work(test, f"tail-call-{LABEL}-native-")
    installed_work = demo.fresh_work(test, f"tail-call-{LABEL}-cli-")
    native_tmp = demo.fresh_work(test, f"tail-call-{LABEL}-native-tmp-")
    native_home = demo.fresh_work(test, f"tail-call-{LABEL}-native-home-")
    jvm_tmp = demo.fresh_work(test, f"tail-call-{LABEL}-jvm-tmp-")
    jvm_home = demo.fresh_work(test, f"tail-call-{LABEL}-jvm-home-")
    (native_work / "Main.hs").write_bytes(source)
    (installed_work / "Main.hs").write_bytes(source)
    copy_dir = demo.fresh_work(test, f"tail-call-{LABEL}-jar-copy-")
    copied_jar = copy_dir / f"{LABEL}-{uuid.uuid4().hex}.jar"
    test.assertEqual((native_work / "Main.hs").read_bytes(), source)
    test.assertEqual((installed_work / "Main.hs").read_bytes(), source)

    jvm_env = demo.clean_env(tmpdir=jvm_tmp, homedir=jvm_home)
    jvm_env.pop("GHCRTS", None)
    jdk_home = demo.cached_jdk_home(java_path, logdir, jvm_env)
    test.assertIsNotNone(jdk_home, "cannot identify runtime JDK")
    assert jdk_home is not None
    release_file = jdk_home / "release"
    test.assertTrue(release_file.is_file(), f"JDK release record is missing: {release_file}")
    test.assertRegex(release_file.read_text(encoding="utf-8"), r'(?m)^JAVA_VERSION="25(?:\.|\")')

    javap = Path(java_path).parent / "javap"
    test.assertTrue(javap.is_file(), "bound runtime JDK lacks its method-inspection tool")

    bound_files = {
        "fixture": _file_binding(fixture),
        "case_tree_helper": _file_binding(Path(tree.__file__)),
        "method_inspection_helper": _file_binding(Path(inspection.__file__)),
        "javap": _file_binding(javap),
        "native_source_copy": _file_binding(native_work / "Main.hs"),
        "installed_source_copy": _file_binding(installed_work / "Main.hs"),
        "native_ghc": _file_binding(PINNED_GHC),
        "installed_cli": _file_binding(cli_path),
        "java": _file_binding(Path(java_path)),
        "jdk_release": _file_binding(release_file),
        "test": _file_binding(Path(__file__)),
        "signed_predicate_helper": _file_binding(Path(shared.__file__)),
        "demo_helper": _file_binding(Path(demo.__file__)),
        "plan_helper": _file_binding(Path(plan_mvp.__file__)),
        "sandbox_helper": _file_binding(Path(jvm_sandbox.__file__)),
        "procgroup_helper": _file_binding(ROOT / "scripts/procgroup.py"),
        "agent_env_helper": _file_binding(ROOT / "scripts/agent_env.py"),
    }
    cli_prefix = _installed_prefix(cli_path).resolve(strict=True)
    for label, relative in (
        ("compiler_jar", "libexec/ghc-jvm/jvm/ghc-jvm-compiler.jar"),
        ("rts_jar", "libexec/ghc-jvm/jvm/ghc-jvm-rts.jar"),
        ("bcprov_jar", "libexec/ghc-jvm/deps/bcprov-jdk18on-1.83.jar"),
        ("qualified_frontend", "libexec/ghc-jvm/frontend/bin/ghc-jvm-frontend"),
        ("validator_schema", "libexec/ghc-jvm/schemas/jstg-v2.schema.json"),
        ("boot_index", "share/ghc-jvm/bootlib.index.json"),
        ("recorded_jdk", "libexec/ghc-jvm/jdk-home.txt"),
        ("frontend_tools", "libexec/ghc-jvm/frontend-tools-path.txt"),
    ):
        resource = cli_prefix / relative
        test.assertTrue(resource.is_file(), f"installed bound resource missing: {relative}")
        bound_files[label] = _file_binding(resource)

    native_bin = native_work / f"{LABEL}-native"
    native_env = demo.clean_env(tmpdir=native_tmp, homedir=native_home)
    native_env.pop("GHCRTS", None)
    installed_env = demo.clean_env(tmpdir=jvm_tmp, homedir=jvm_home)
    installed_env.pop("GHCRTS", None)
    test.assertNotIn("GHCRTS", native_env)
    test.assertNotIn("GHCRTS", installed_env)
    compile_native_argv = [str(PINNED_GHC), "+RTS", "-M384m", "-RTS",
                           "-O1", "-rtsopts", "Main.hs", "-o", str(native_bin)]
    native_run_argv = [str(native_bin), "+RTS", "-M384m", "-RTS"]
    jar = installed_work / f"{LABEL}.jar"
    installed_compile_argv = [cli, "+RTS", "-M384m", "-RTS", "-O1",
                              "Main.hs", "-o", str(jar)]
    commands = {
        "native_compile_declared": [str(PINNED_GHC), "-O1", "-rtsopts", "Main.hs", "-o", str(native_bin)],
        "native_compile_effective": _limited(compile_native_argv),
        "installed_compile_declared": [cli, "-O1", "Main.hs", "-o", str(jar)],
        "installed_compile_effective": _limited(installed_compile_argv),
        "native_run_declared": native_run_argv,
        "java_declared": [java_path, "-jar", str(copied_jar)],
    }
    bindings_record = logdir / f"{LABEL}.inputs.json"
    def write_input_record() -> None:
        bindings_record.write_text(json.dumps({
            "case": LABEL, "corpus_count": CORPUS_COUNT, "selected_count": 1,
            "GHCRTS": "absent", "CLI_native_heap_MiB": 384, "frontend_heap_override": None,
            "files": bound_files, "commands": commands,
            "jdk_release": release_file.read_text(encoding="utf-8"),
        }, sort_keys=True, indent=2) + "\n", encoding="utf-8")
    write_input_record()
    compiled_native = demo.run_child(
        test, logdir, f"{LABEL}-native-compile", _limited(compile_native_argv),
        native_work, COMPILE_TIMEOUT, native_env,
    )
    demo.retain_build(logdir, f"{LABEL}-native-compile", native_work / "Main.hs", native_bin)
    test.assertEqual(compiled_native.returncode, 0,
                     f"{LABEL}: native -O1 compile failed; log: {logdir}")
    test.assertTrue(native_bin.is_file(), "native compiler reported success without binary")
    native_result = jvm_sandbox.launch(
        native_run_argv, readable=jvm_sandbox.native_inputs(native_bin), jdk=None,
        timeout=float(demo.RUN_TIMEOUT), cpu_seconds=60,
        env_extra={"HOME": str(native_home)},
    )
    demo.write_run_log(logdir, f"{LABEL}-native-run", argv=native_run_argv,
                       cwd=native_work, returncode=native_result.status,
                       stdout=native_result.stdout, stderr=native_result.stderr)
    test.assertIsNone(native_result.ended, f"native process ended abnormally: {native_result.ended}")
    test.assertEqual(native_result.status, 0, f"native process failed; log: {logdir}")
    test.assertEqual(native_result.stderr, b"", "native stderr must be empty")
    native_rows = _observations(native_result.stdout)

    installed_result = demo.run_child(
        test, logdir, f"{LABEL}-installed-compile",
        _limited(installed_compile_argv), installed_work,
        COMPILE_TIMEOUT, installed_env,
    )
    demo.retain_build(logdir, f"{LABEL}-installed-compile", installed_work / "Main.hs", jar)
    test.assertEqual(installed_result.returncode, 0,
                     f"{LABEL}: ordinary installed CLI compile failed; log: {logdir}")
    test.assertTrue(jar.is_file(), "installed CLI reported success without standalone JAR")
    attribution = _check_receipt(test, jar, source)
    attribution["emitted_method_inspection"] = _inspect_class(
        test, jar, attribution, javap, logdir, installed_env)

    test.assertFalse(copied_jar.is_relative_to(cli_prefix),
                     "standalone JAR copy must be outside the installed compiler prefix")
    test.assertFalse(installed_work.resolve().is_relative_to(copy_dir.resolve()),
                     "standalone JAR copy directory must not contain compiler outputs")
    shutil.copy2(jar, copied_jar)
    original_jar_sha256 = _sha(jar.read_bytes())
    test.assertEqual(_sha(copied_jar.read_bytes()), original_jar_sha256)
    test.assertEqual(sorted(path.name for path in copy_dir.iterdir()), [copied_jar.name],
                     "standalone copy directory must contain only the copied JAR")
    pgrep = shutil.which("pgrep")
    test.assertIsNotNone(pgrep, "owned process cleanup assertion requires pgrep")

    _check_process_probe(test, copied_jar.name, copy_dir, jvm_env)
    outputs: list[bytes] = []
    launch_deltas = []
    for number in (1, 2):
        tmp_before = demo.snapshot_tree(jvm_tmp)
        home_before = demo.snapshot_tree(jvm_home)
        runtime_argv = [java_path, "-jar", str(copied_jar)]
        sandboxed = demo.sandboxed_argv(
            test, logdir, f"{LABEL}-jar-{number}", runtime_argv, copy_dir, jvm_env,
        )
        commands[f"java_{number}_effective"] = _limited(sandboxed)
        write_input_record()
        launched = demo.run_child(
            test, logdir, f"{LABEL}-jar-{number}", _limited(sandboxed),
            copy_dir, demo.RUN_TIMEOUT, jvm_env,
        )
        test.assertEqual(launched.returncode, 0, f"{LABEL}: plain java -jar failed; log: {logdir}")
        test.assertEqual(launched.stderr, b"", f"{LABEL}: JAR stderr is not empty")
        test.assertEqual(_sha(copied_jar.read_bytes()), original_jar_sha256,
                         f"{LABEL}: copied JAR changed during launch {number}")
        test.assertEqual(_sha(jar.read_bytes()), original_jar_sha256,
                         f"{LABEL}: compiler output JAR changed during launch {number}")
        rows = _observations(launched.stdout)
        test.assertEqual(launched.stdout, native_result.stdout,
                         f"{LABEL}: JAR launch {number} differs byte-for-byte from fresh native GHC")
        test.assertEqual(rows, native_rows)
        tmp_delta = demo.without_jvm_admin(demo.snapshot_tree(jvm_tmp) - tmp_before)
        home_delta = sorted(demo.snapshot_tree(jvm_home) - home_before)
        launch_deltas.append({"tmp": tmp_delta, "home": home_delta})
        test.assertEqual(tmp_delta, [], f"{LABEL}: JVM left tmp files {tmp_delta}")
        test.assertEqual(home_delta, [], f"{LABEL}: JVM left home files {home_delta}")
        probe_ok, pids = demo.pgrep_marker(copied_jar.name)
        test.assertTrue(probe_ok, f"pgrep failed after {LABEL} launch: {pids}")
        test.assertEqual(pids, [], f"{LABEL}: Java process remains after launch: {pids}")
        outputs.append(launched.stdout)
    test.assertEqual(outputs[0], outputs[1], "two standalone JAR launches disagree")
    test.assertEqual(_sha(copied_jar.read_bytes()), original_jar_sha256,
                     "copied JAR changed after both launches")
    test.assertEqual(_sha(jar.read_bytes()), original_jar_sha256,
                     "compiler output JAR changed after both launches")
    native_assets = sorted(path for path in demo.snapshot_tree(jvm_tmp)
                           if Path(path).name.startswith(demo.NATIVE_DIR_STEM))
    test.assertEqual(native_assets, [], f"extracted native assets remain: {native_assets}")
    test.assertEqual(sorted(path.name for path in copy_dir.iterdir()), [copied_jar.name],
                     "standalone copy directory changed during launches")
    test.assertEqual((native_work / "Main.hs").read_bytes(), source)
    test.assertEqual((installed_work / "Main.hs").read_bytes(), source)
    test.assertEqual(fixture.read_bytes(), source, "source fixture changed during the case")
    _assert_file_bindings(test, bound_files)
    write_input_record()
    (logdir / f"{LABEL}.attribution.json").write_text(json.dumps({
        "fixture": FIXTURE, "source_sha256": _sha(source),
        "native_stdout_sha256": _sha(native_result.stdout),
        "jar_stdout_sha256": [_sha(output) for output in outputs],
        "selected": attribution, "launch_owned_dir_deltas": launch_deltas,
        "extracted_native_asset_dirs": native_assets,
    }, sort_keys=True, indent=2) + "\n", encoding="utf-8")



class NativeIntTailCallPipeline(unittest.TestCase):
    """One original program; skip never establishes compiled acceptance."""
    maxDiff = None

    def test_saturated_own_int_tail_call(self):
        _run_case(self)


def _sample_document():
    """Partial synthetic evidence, never passed off as a producer capture."""
    doc = copy.deepcopy(tree._sample_document())
    caller = doc["bindings"][0]["binds"][0]
    identity = caller["binder"]["id"]
    formal = caller["rhs"]["args"][0]["id"]
    temporary = {"entity": "binding", "ns": "v", "name": "x", "ord": 1}
    callee_id = {"entity": "binding", "unit": "main", "module": "Main", "ns": "v",
                 "name": "$wcompilerRecordedQuotient", "ord": 0}
    own = {"entity": "binding", "ns": "v", "name": "q", "ord": 0}
    caller["rhs"]["args"] = [{"id": formal, "reps": ["int"]}]
    caller["rhs"]["body"] = {
        "e": "case", "scrut": _op("+#", copy.deepcopy(formal), "2"),
        "binder": {"id": copy.deepcopy(temporary), "reps": ["int"]},
        "alt_type": {"t": "prim", "rep": "int"},
        "alts": [{"con": {"c": "default"}, "binders": [], "rhs": {
            "e": "app", "fun": copy.deepcopy(callee_id), "args": [{"var": copy.deepcopy(temporary)}]}}]}
    callee = {"binder": {"id": callee_id, "reps": ["lifted"], "exported": False},
              "rhs": {"kind": "closure", "update": "reentrant", "ccs": "dont-care", "free": [],
                      "args": [{"id": own, "reps": ["int"]}], "body": _op("quotInt#", copy.deepcopy(own), "3"),
                      "type_reps": ["int"]}}
    doc["bindings"].insert(1, {"kind": "bind", "rec": False, "binds": [callee]})
    # The existing synthetic root reaches its wrapper/runMainIO and the caller.
    doc["bindings"][-1]["binds"][0]["rhs"]["body"]["args"] = [{"var": copy.deepcopy(identity)}]
    return doc


def _sample_listing():
    instructions = ["aload_1", "getfield #1 // Field ghcjvm/rts/Fiber.w:[J", "iconst_0", "laload",
                    "lstore_2", "lload_2", "ldc2_w #2 // long 2l", "ladd", "lstore 4", "aload_1",
                    "getfield #1 // Field ghcjvm/rts/Fiber.w:[J", "iconst_0", "lload 4", "lastore",
                    "aload_1", "aload_0", "getfield #3 // Field infos:[Lghcjvm/rts/Info;", "bipush 31",
                    "aaload", "putfield #4 // Field ghcjvm/rts/Fiber.next:Lghcjvm/rts/Info;", "iconst_0", "ireturn"]
    return ("  private int b23(ghcjvm.rts.Fiber);\n    descriptor: (Lghcjvm/rts/Fiber;)I\n    Code:\n" +
            "\n".join(f"    {i}: {instruction}" for i, instruction in enumerate(instructions)) +
            "\n  private int b31(ghcjvm.rts.Fiber);\n    descriptor: (Lghcjvm/rts/Fiber;)I\n    Code:\n    0: iconst_0\n    1: ireturn\n")


class IntTailCallEvidenceChecks(unittest.TestCase):
    """Pure protocol controls; no tool, compiler, native binary or JAR runs."""
    maxDiff = None
    source = b"partial synthetic evidence, not native expected output\n"

    def archive(self, *, document=None, plan_change=None, receipt_change=None, link_change=None,
                entry_change=None, extra=()):
        document = copy.deepcopy(_sample_document() if document is None else document)
        caller, callee = _pairs(_sample_document())[0]
        worker = {key: caller[key] for key in shared.WORKER_KEYS}
        doc_bytes = json.dumps(document, sort_keys=True).encode()
        owner = "hs/main/Main"
        method = {"owner": owner, "name": "b23"}
        target = {"identity": copy.deepcopy(callee), "method": {"owner": owner, "name": "b31"}, "class_entry": owner + ".class"}
        plan = {"plan_schema": 1, "profile": "mplan-blockInt-v1", "descriptor": "(Lghcjvm/rts/Fiber;)I",
                "worker": copy.deepcopy(worker), "method": method, "doc_sha256": _sha(doc_bytes),
                "source_sha256": _sha(self.source), "source_meta": {}, "regions": [],
                "limits": {"max_slots": 16, "max_instructions": 64, "max_labels": 16},
                "reserved": [{"slot": 0, "cat": 1, "type": "ref", "role": "receiver"},
                             {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"}],
                "slots": [{"start": n, "cat": 2, "type": "long"} for n in (2, 4)], "code": _expected_code(target),
                "admission": {"worker": copy.deepcopy(worker), "gate": "native-plan-v1.5",
                              "doc_sha256": _sha(doc_bytes), "source_sha256": _sha(self.source)}}
        if plan_change:
            plan_change(plan)
        plan_bytes = json.dumps(plan, sort_keys=True).encode()
        class_bytes = b"fake class; pure evidence only, never JVM loaded"
        receipt = {"plan_receipt_schema": 1, "worker": copy.deepcopy(worker), "source_sha256": _sha(self.source),
                   "plan_sha256": _sha(plan_bytes), "emitted_class": owner + ".class", "class_sha256": _sha(class_bytes)}
        if receipt_change:
            receipt_change(receipt)
        link = {"format": "ghc-jvm-link", "version": 2, "rts_abi": "ghc-jvm-rts-0.4-draft", "unit": "main", "module": "Main", "class": owner,
                "bindings": [{"id": copy.deepcopy(identity), "label": label, "kind": "function", "arity": 1,
                              "arg_reps": ["int"], "result_reps": ["int"], "refs": refs}
                             for identity, label, refs in ((caller, 23, [copy.deepcopy(callee)]), (callee, 31, []))]}
        if link_change:
            link_change(link)
        entry = copy.deepcopy(EXPECTED_ENTRY)
        if entry_change:
            entry_change(entry)
        result = io.BytesIO()
        with zipfile.ZipFile(result, "w") as archive:
            for path, value in ((DOC_PATH, doc_bytes), (PLAN_PATH, plan_bytes),
                                (RECEIPT_PATH, json.dumps(receipt).encode()), (owner + ".class", class_bytes),
                                (owner + ".link.json", json.dumps(link).encode()), (ENTRY_PATH, json.dumps(entry).encode()),
                                ("META-INF/MANIFEST.MF", b"Manifest-Version: 1.0\r\nMain-Class: ghcjvm.rts.JarMain\r\n\r\n"),
                                ("ghcjvm/rts/JarMain.class", b"fake launcher; evidence only"), *extra):
                archive.writestr(path, value)
        result.seek(0)
        return result

    def check(self, **changes):
        return _check_receipt(self, self.archive(**changes), self.source)

    def test_original_source_binding_and_twelve_observation_grammar(self):
        self.assertEqual(_sha((ROOT / FIXTURE).read_bytes()), FIXTURE_SHA256)
        self.assertEqual((ROOT / FIXTURE).read_bytes().count(b"{-# NOINLINE "), 2)
        self.assertEqual(len(_observations(b"0\n" * 12)), 12)
        for output in (b"0\n" * 11, b"0\n" * 13, b"+1\n" * 12, b"0\r\n" * 12,
                       b"00\n" * 12, b"9223372036854775808\n" * 12):
            with self.subTest(output=output), self.assertRaises(ValueError):
                _observations(output)

    def test_recorded_install_layout_is_explicit(self):
        self.assertEqual(_installed_prefix(Path("/owned/prefix/bin/compiler")), Path("/owned/prefix"))
        self.assertEqual(_installed_prefix(Path("/owned/prefix/libexec/ghc-jvm/compiler")), Path("/owned/prefix"))
        with self.assertRaises(ValueError):
            _installed_prefix(Path("/arbitrary/compiler"))

    def test_complete_evidence_and_original_full_id_discovery(self):
        selected = self.check()
        self.assertEqual(selected["identity"]["name"], "$wactualChosen")
        self.assertEqual(selected["callee_identity"]["ord"], 0)
        self.assertEqual(selected["target"]["method"]["name"], "b31")
        self.assertTrue(selected["entry_reachable_runMainIO"])
        _check_bytecode(self, _sample_listing(), selected)

    def test_source_shape_refuses_case_app_or_leaf_rewriting(self):
        for mutate in (
            lambda d: d["bindings"][0]["binds"][0]["rhs"]["body"]["scrut"]["op"].update(name="-#"),
            lambda d: d["bindings"][0]["binds"][0]["rhs"]["body"]["scrut"]["args"][1]["lit"].update(value="02"),
            lambda d: d["bindings"][0]["binds"][0]["rhs"]["body"]["alts"][0]["rhs"].update(args=[]),
            lambda d: d["bindings"][0]["binds"][0]["rhs"]["body"]["alts"][0]["rhs"]["args"][0]["var"].update(ord=0),
            lambda d: d["bindings"][0]["binds"][0]["rhs"]["body"]["alts"][0]["binders"].append({}),
            lambda d: d["bindings"][1]["binds"][0]["rhs"]["body"]["op"].update(name="+#"),
            lambda d: d["bindings"][1]["binds"][0]["rhs"]["body"]["args"][1]["lit"].update(value="4"),
        ):
            document = _sample_document()
            mutate(document)
            with self.subTest(mutate=mutate), self.assertRaises((AssertionError, ValueError)):
                self.check(document=document)

    def test_recursive_captured_wrong_rep_or_arity_functions_refuse(self):
        for index in (0, 1):
            for mutate in (lambda g: g.update(rec=True),
                           lambda g: g["binds"][0]["rhs"].update(free=[{}]),
                           lambda g: g["binds"][0]["rhs"].update(update="updatable"),
                           lambda g: g["binds"][0]["rhs"].update(args=[]),
                           lambda g: g["binds"][0]["rhs"].update(type_reps=["word"]),
                           lambda g: g["binds"][0]["rhs"]["args"][0].update(reps=["word"])):
                document = _sample_document()
                mutate(document["bindings"][index])
                with self.subTest(index=index), self.assertRaises((AssertionError, ValueError)):
                    self.check(document=document)

    def test_full_identity_parent_ordinal_scope_and_duplicates_refuse(self):
        for mutate in (lambda d: d["bindings"][1]["binds"][0]["binder"]["id"].pop("ord"),
                       lambda d: d["bindings"][1]["binds"][0]["binder"]["id"].update(parent=""),
                       lambda d: d["bindings"][1]["binds"][0]["binder"]["id"].update(unit="other"),
                       lambda d: d["bindings"].append(copy.deepcopy(d["bindings"][0])),
                       lambda d: d["bindings"].append(copy.deepcopy(d["bindings"][1]))):
            document = _sample_document()
            mutate(document)
            with self.subTest(mutate=mutate), self.assertRaises((AssertionError, ValueError)):
                self.check(document=document)

    def test_plan_target_every_identity_method_class_field_bound(self):
        for key, value in (("entity", "constructor"), ("unit", "other"), ("module", "Other"),
                           ("name", "guessed"), ("ns", "f"), ("parent", ""), ("ord", 1)):
            with self.subTest(key=key), self.assertRaises(AssertionError):
                self.check(plan_change=lambda p, k=key, v=value: p["code"][17]["target"]["identity"].update({k: v}))
        for mutate in (lambda t: t["identity"].pop("ord"), lambda t: t["method"].update(name="b32"),
                       lambda t: t["method"].update(owner="hs/other/Main"),
                       lambda t: t.update(class_entry="relocated.class"), lambda t: t.update(extra=True)):
            with self.subTest(mutate=mutate), self.assertRaises(AssertionError):
                self.check(plan_change=lambda p, f=mutate: f(p["code"][17]["target"]))

    def test_exact_v15_stack_bank_and_CONTINUE_wire(self):
        for mutate in (lambda p: p["admission"].update(gate="native-plan-v1.4"),
                       lambda p: p["code"][19].update(value=2), lambda p: p["code"][12].update(value=1),
                       lambda p: p["code"][7].update(value="3"), lambda p: p["code"].pop(18),
                       lambda p: p["code"][16].update(slot=1), lambda p: p["slots"][1].update(start=6),
                       lambda p: p["limits"].update(max_instructions=65),
                       lambda p: p["limits"].update(max_slots=True)):
            with self.subTest(mutate=mutate), self.assertRaises(AssertionError):
                self.check(plan_change=mutate)

    def test_final_link_labels_function_shape_and_callee_ref_bound(self):
        for mutate in (lambda l: l["bindings"][1].update(label=32),
                       lambda l: l["bindings"][0].update(refs=[]),
                       lambda l: l["bindings"][1].update(kind="caf"),
                       lambda l: l["bindings"][1].update(arity=2),
                       lambda l: l["bindings"][1].update(arg_reps=["lifted"]),
                       lambda l: l["bindings"][1]["id"].pop("ord"),
                       lambda l: l["bindings"].append(copy.deepcopy(l["bindings"][1])),
                       lambda l: l.update(**{"class": "other"})):
            with self.subTest(mutate=mutate), self.assertRaises(AssertionError):
                self.check(link_change=mutate)

    def test_source_doc_plan_class_hashes_are_not_optional(self):
        for key in ("source_sha256", "plan_sha256", "class_sha256"):
            with self.subTest(key=key), self.assertRaises(AssertionError):
                self.check(receipt_change=lambda r, k=key: r.update({k: "0" * 64}))
        for key in ("source_sha256", "doc_sha256"):
            for site in ("plan", "admission"):
                with self.subTest(key=key, site=site), self.assertRaises(AssertionError):
                    self.check(plan_change=lambda p, k=key, s=site: (p if s == "plan" else p[s]).update({k: "0" * 64}))

    def test_entry_and_pair_must_be_reachable(self):
        with self.assertRaises(AssertionError):
            self.check(entry_change=lambda e: e.update(io=False))
        document = _sample_document()
        document["bindings"][-1]["binds"][0]["rhs"]["body"]["args"] = []
        with self.assertRaisesRegex(AssertionError, "unreachable"):
            self.check(document=document)

    def test_emitted_bytecode_mutations_are_discriminating(self):
        attribution = self.check()
        for old, new in (("bipush 31", "bipush 32"), ("iconst_0\n    21: ireturn", "iconst_2\n    21: ireturn"),
                         ("Fiber.next:", "Fiber.other:"), ("Field infos:", "Field other:"),
                         ("lload 4", "lload 6"), ("ladd", "lsub"), ("long 2l", "long 3l"),
                         ("descriptor: (Lghcjvm/rts/Fiber;)I", "descriptor: (Lghcjvm/rts/Fiber;)J"),
                         ("private int b31(", "private int b32(")):
            self.assertIn(old, _sample_listing())
            with self.subTest(old=old), self.assertRaises((AssertionError, ValueError)):
                _check_bytecode(self, _sample_listing().replace(old, new), attribution)

    def test_json_duplicates_and_non_json_constants_refuse(self):
        for data in (b'{"a":1,"a":2}', b'{"a":NaN}', b'{"a":Infinity}'):
            with self.subTest(data=data), self.assertRaises(ValueError):
                _json(data)

    def test_missing_lease_is_loud_skip_not_acceptance(self):
        with mock.patch.dict(os.environ, {}, clear=True), mock.patch.object(demo, "need_cmd") as command:
            with self.assertRaisesRegex(unittest.SkipTest, "NOT ACCEPTANCE"):
                plan_mvp.need_leased(self)
            command.assert_not_called()

    def test_original_fixture_checked_before_lease_and_no_cached_source(self):
        with mock.patch.object(plan_mvp, "need_leased", side_effect=unittest.SkipTest("NOT ACCEPTANCE")) as lease:
            with self.assertRaises(unittest.SkipTest):
                _run_case(self)
            lease.assert_called_once_with(self)


if __name__ == "__main__":
    unittest.main()
