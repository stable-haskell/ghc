# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Source/reference controls and native-first source-to-JAR acceptance.

The source controls bind the original matcher fixture and fresh edge
programs, and independently calculate machine-Int results. The maintained
native-first selector exercises the existing seven-vector input-matrix
fixture through pinned GHC and the installed CLI, then checks the actual
copied JAR's v1.11 sidecar, supplied Info descriptors, and Codegen replay
receipt for both entry and resume bodies. It remains scoped to this program
and is not broad non-tail-call or compatibility qualification.
"""
from __future__ import annotations

import copy
import hashlib
import importlib.util
import json
import re
import shutil
import sys
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
FIXTURE_ROOT = ROOT / "native-hs/plan-int-nontail-call/fixtures"
WORD_BITS = 64
WORD_MODULUS = 1 << WORD_BITS
WORD_SIGN = 1 << (WORD_BITS - 1)

# Input pairs and expected rows are independent mathematical reference data,
# not observations captured from either compiler.
CASES = {
    "left-negative": {
        "sha256": "1ad431a2b016ba5b22a9f87cc30e3ab03eb6734dc5df4ef0f0b520109c116fa6",
        "inputs": ((-7, 1), (-42, 17), (-1, -1)),
        "rows": (-5, -24, -1),
    },
    "right-negative": {
        "sha256": "196914d8ffad2d127533df115869d5902b5a2f94f10703c98d4728b23e9f4556",
        "inputs": ((7, -9), (42, -17), (1, -1)),
        "rows": (-1, 26, 1),
    },
    "overflow": {
        "sha256": "09afbba87d0369b0eb38b3bcccb6e311e81cdcc3b342524903e36eb6ac0978f2",
        "inputs": (
            ((1 << 63) - 1, 0),
            (-(1 << 63), -1),
            ((1 << 63) - 1, (1 << 63) - 1),
            (-(1 << 63), -(1 << 63)),
        ),
        "rows": (-(1 << 63), -(1 << 63), -1, 1),
    },
    "input-matrix": {
        "sha256": "61acedd2bbabac53522ca722d76014350bace06f500283717b5d611d0b31ecb4",
        "inputs": (
            (20, 21),
            (7, -9),
            (-7, 9),
            ((1 << 63) - 1, 0),
            (0, (1 << 63) - 1),
            (-(1 << 63), 0),
            (-(1 << 63), -(1 << 63)),
        ),
        "rows": (42, -1, 3, -(1 << 63), -(1 << 63), -(1 << 63) + 1, 1),
    },
}
ORIGINAL_SOURCE_SHA256 = "c331f0d5b423b5c4ecf9e288543e50e147cc2f96d8457b9f5760352c73a02aed"
WORKER_SOURCE = (
    "{-# NOINLINE rawCallee #-}\n"
    "rawCallee :: Int# -> Int#\n"
    "rawCallee y = y +# 1#\n\n"
    "{-# NOINLINE rawCaller #-}\n"
    "rawCaller :: Int# -> Int# -> Int#\n"
    "rawCaller x y = case rawCallee y of r -> x +# r\n"
)

FRAME_PATH = "META-INF/ghcjvm/non-tail-frame-plan.json"
FRAME_RECEIPT_PATH = "META-INF/ghcjvm/non-tail-frame-plan-receipt.json"
JSTG_PATH = "META-INF/ghcjvm/jstg.json"


def _load_helper(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


cli_basics = _load_helper(
    "cli_basics_for_int_nontail_frame_e2e",
    ROOT / "tests/e2e/test_native_installed_cli_basics.py",
)
fp_negate = _load_helper(
    "fp_negate_for_int_nontail_frame_e2e",
    ROOT / "tests/e2e/test_native_fp_negate_pipeline.py",
)
demo = cli_basics.demo


def _strict_json(raw: bytes, what: str):
    def unique_object(pairs):
        result = {}
        for key, value in pairs:
            if key in result:
                raise ValueError(f"duplicate JSON key {key!r} in {what}")
            result[key] = value
        return result

    return json.loads(raw.decode("utf-8", errors="strict"), object_pairs_hook=unique_object)


def _assert_json_equal(test: unittest.TestCase, actual, expected, what: str) -> None:
    """Compare a frozen JSON value without Python's bool/int coercion."""
    test.assertIs(type(actual), type(expected), f"{what}: JSON value type differs")
    if isinstance(expected, dict):
        test.assertEqual(set(actual), set(expected), f"{what}: keys differ")
        for key, value in expected.items():
            _assert_json_equal(test, actual[key], value, f"{what}.{key}")
    elif isinstance(expected, list):
        test.assertEqual(len(actual), len(expected), f"{what}: length differs")
        for index, (actual_item, expected_item) in enumerate(zip(actual, expected)):
            _assert_json_equal(test, actual_item, expected_item, f"{what}[{index}]")
    else:
        test.assertEqual(actual, expected, f"{what}: value differs")


def _assert_frame_receipt_metadata(
    test: unittest.TestCase, receipt: dict, frame: dict,
    entry_method: dict, frame_bytes: bytes,
) -> None:
    """Check receipt-only evidence against its supplied frame and method."""
    test.assertEqual(set(receipt), {
        "class_sha256", "emitted_class", "entry_info",
        "non-tail-call-replay-receipt-v1", "plan_sha256", "replay", "resume_info",
    })
    _assert_json_equal(test, receipt["entry_info"], frame["entry_info"],
                       "receipt entry Info")
    _assert_json_equal(test, receipt["resume_info"], frame["resume_info"],
                       "receipt resume Info")
    test.assertEqual(receipt["plan_sha256"], hashlib.sha256(frame_bytes).hexdigest(),
                     "receipt does not bind frame sidecar bytes")
    test.assertEqual(set(receipt["replay"]), {"entry_block", "resume_block"})
    entry_block = receipt["replay"]["entry_block"]
    resume_block = receipt["replay"]["resume_block"]
    test.assertIs(type(entry_block), int, "entry block id is not an integer")
    test.assertIs(type(resume_block), int, "resume block id is not an integer")
    test.assertGreaterEqual(entry_block, 0)
    test.assertGreaterEqual(resume_block, 0)
    test.assertNotEqual(entry_block, resume_block)
    test.assertEqual(set(entry_method), {"name", "owner"})
    test.assertIsInstance(entry_method["name"], str)
    test.assertIsNotNone(re.fullmatch(r"b(?:0|[1-9][0-9]*)", entry_method["name"]))
    test.assertEqual(entry_method["name"], f"b{entry_block}",
                     "recorded entry method does not match replay entry block")


def _assert_frame_jar(test: unittest.TestCase, jar: Path, source: bytes) -> dict:
    """Bind both Haskell bodies and actual Codegen replay to this JAR."""
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        test.assertEqual(len(names), len(set(names)), "duplicate JAR entry")
        for required in (FRAME_PATH, FRAME_RECEIPT_PATH, JSTG_PATH):
            test.assertEqual(names.count(required), 1,
                             f"missing {required}; ordinary lowering is not acceptance")

        frame_bytes = archive.read(FRAME_PATH)
        receipt_bytes = archive.read(FRAME_RECEIPT_PATH)
        doc_bytes = archive.read(JSTG_PATH)
        frame = _strict_json(frame_bytes, "frame sidecar")
        receipt = _strict_json(receipt_bytes, "frame replay receipt")
        doc = _strict_json(doc_bytes, "embedded JSTG")
        test.assertEqual(set(frame), {"entry", "entry_info", "kind", "resume", "resume_info"})
        test.assertEqual(frame["kind"], "non-tail-call-frame-v1")
        entry, resume = frame["entry"], frame["resume"]
        info_shapes = (
            (frame["entry_info"], {"kind": "FUNCTION", "arity": 2, "words": 2,
                                  "refs": 0, "saved_words": 0, "saved_refs": 0}),
            (frame["resume_info"], {"kind": "RETURN_POINT", "arity": 1, "words": 1,
                                   "refs": 0, "saved_words": 1, "saved_refs": 0}),
        )
        for supplied, expected in info_shapes:
            _assert_json_equal(test, supplied, expected, "supplied Info descriptor")

        plan_keys = {
            "admission", "code", "descriptor", "doc_sha256", "limits", "method",
            "plan_schema", "profile", "regions", "reserved", "slots", "source_meta",
            "source_sha256", "worker",
        }
        for body in (entry, resume):
            test.assertEqual(set(body), plan_keys)
            test.assertIs(type(body["plan_schema"]), int)
            test.assertEqual(body["plan_schema"], 1)
            test.assertEqual(body["profile"], "mplan-blockInt-v1")
            test.assertEqual(body["descriptor"], "(Lghcjvm/rts/Fiber;)I")
            test.assertEqual(body["source_sha256"], _sha(source))
            test.assertEqual(body["doc_sha256"], hashlib.sha256(doc_bytes).hexdigest())
        test.assertEqual(entry["worker"], resume["worker"])
        test.assertEqual(set(entry["method"]), {"name", "owner"})
        test.assertEqual(entry["method"], resume["method"])
        test.assertIsInstance(entry["method"]["name"], str)
        test.assertTrue(entry["method"]["name"])
        test.assertIsInstance(entry["method"]["owner"], str)
        test.assertEqual(entry["admission"], resume["admission"])
        worker = entry["worker"]
        test.assertEqual(set(worker), {"unit", "module", "name", "ns"})
        test.assertEqual(worker, {"unit": "main", "module": "Main",
                                  "name": "rawCaller", "ns": "v"})
        _assert_json_equal(test, entry["admission"], {
            "worker": worker,
            "doc_sha256": entry["doc_sha256"],
            "source_sha256": entry["source_sha256"],
            "gate": "native-plan-v1.11",
        }, "entry admission")

        _assert_frame_receipt_metadata(test, receipt, frame, entry["method"], frame_bytes)
        ownership = receipt["non-tail-call-replay-receipt-v1"]
        test.assertEqual(set(ownership), {
            "callee", "docHash", "gate", "kind", "method", "reserve", "resume",
            "srcHash", "worker",
        })
        test.assertEqual(ownership["worker"], worker)
        test.assertEqual(set(ownership["method"]), {"name", "owner"})
        test.assertEqual(ownership["method"], entry["method"])
        test.assertEqual(ownership["gate"], "native-plan-v1.11")
        test.assertEqual(ownership["kind"], "non-tail-call-ownership-v1")
        test.assertEqual(ownership["docHash"], entry["doc_sha256"])
        test.assertEqual(ownership["srcHash"], _sha(source))
        _assert_json_equal(test, ownership["reserve"], {"words": 1, "refs": 1},
                           "frame reserve")
        _assert_json_equal(test, ownership["resume"], {"label": "return_point", "result": 2},
                           "resume receipt")
        emitted_class = receipt["emitted_class"]
        test.assertIsInstance(emitted_class, str)
        test.assertTrue(emitted_class.endswith(".class"))
        test.assertEqual(names.count(emitted_class), 1)
        class_bytes = archive.read(emitted_class)
        test.assertEqual(hashlib.sha256(class_bytes).hexdigest(), receipt["class_sha256"])
        owner = emitted_class[:-len(".class")]
        test.assertEqual(entry["method"]["owner"], owner)
        target_ops = [op for op in entry["code"] if op.get("op") == "get_callee_info"]
        test.assertEqual(len(target_ops), 1)
        target = target_ops[0]["target"]
        test.assertEqual(set(target), {"class_entry", "identity", "method"})
        test.assertEqual(target["class_entry"], ownership["callee"]["classEntry"])
        _assert_json_equal(test, ownership["callee"], {
            "classEntry": target["class_entry"],
            "method": target["method"]["name"],
            "owner": target["method"]["owner"],
        }, "callee ownership")
        _assert_json_equal(test, target["method"], {
            "name": ownership["callee"]["method"],
            "owner": ownership["callee"]["owner"],
        }, "callee method binding")
        test.assertEqual(target["class_entry"], owner + ".class")

        module = doc.get("module")
        test.assertEqual(module, {"unit": "main", "name": "Main"})
        all_ids = [
            binding.get("binder", {}).get("id")
            for group in doc.get("bindings", [])
            if group.get("kind") == "bind"
            for binding in group.get("binds", [])
        ]
        caller_matches = [identity for identity in all_ids if isinstance(identity, dict)
                          and all(identity.get(field) == worker[field]
                                  for field in ("unit", "module", "name", "ns"))]
        test.assertEqual(len(caller_matches), 1, "caller worker must resolve uniquely in embedded JSTG")
        test.assertEqual(caller_matches[0].get("entity"), "binding")
        callee_identity = target["identity"]
        test.assertIsInstance(callee_identity, dict)
        test.assertEqual(callee_identity.get("name"), "rawCallee")
        test.assertEqual(callee_identity.get("module"), "Main")
        callee_matches = [identity for identity in all_ids
                          if isinstance(identity, dict) and identity == callee_identity]
        test.assertEqual(len(callee_matches), 1, "callee full identity must resolve uniquely in embedded JSTG")
        _assert_json_equal(test, callee_matches[0], callee_identity,
                           "callee full identity in embedded JSTG")

        replay = receipt["replay"]
        test.assertTrue(any(op.get("op") == "put_next" for op in entry["code"]))
        test.assertTrue(any(op.get("op") == "pop_w" for op in resume["code"]))
        test.assertTrue(any(op.get("op") == "ladd" for op in resume["code"]))
        return {
            "frame_sha256": hashlib.sha256(frame_bytes).hexdigest(),
            "receipt_sha256": hashlib.sha256(receipt_bytes).hexdigest(),
            "class_sha256": receipt["class_sha256"],
            "emitted_class": emitted_class,
            "caller_method": entry["method"],
            "callee": ownership["callee"],
            "replay": replay,
            "source_sha256": _sha(source),
            "doc_sha256": hashlib.sha256(doc_bytes).hexdigest(),
        }


def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _wrap_int(value: int) -> int:
    unsigned = value % WORD_MODULUS
    return unsigned - WORD_MODULUS if unsigned >= WORD_SIGN else unsigned


def _reference(x: int, y: int) -> int:
    """Evaluate rawCallee y = y +# 1#; rawCaller x y = x +# result."""
    return _wrap_int(x + _wrap_int(y + 1))


class NonTailSourcePreparation(unittest.TestCase):
    maxDiff = None

    def test_original_single_word_fixture_is_unchanged(self) -> None:
        source = (FIXTURE_ROOT / "single-word/Main.hs").read_bytes()
        self.assertEqual(_sha(source), ORIGINAL_SOURCE_SHA256)
        self.assertIn(WORKER_SOURCE.encode("utf-8"), source)

    def test_fresh_fixtures_keep_the_exact_worker_shape(self) -> None:
        for name, case in CASES.items():
            with self.subTest(case=name):
                source = (FIXTURE_ROOT / name / "Main.hs").read_bytes()
                self.assertEqual(_sha(source), case["sha256"])
                text = source.decode("utf-8", errors="strict")
                self.assertEqual(text.count("{-# NOINLINE rawCallee #-}"), 1)
                self.assertEqual(text.count("{-# NOINLINE rawCaller #-}"), 1)
                self.assertEqual(text.count(WORKER_SOURCE), 1)
                if name == "input-matrix":
                    self.assertIn("emit (I# x, I# y) = print (I# (rawCaller x y))", text)
                    self.assertIn("main = mapM_ emit inputs", text)
                else:
                    for x, y in case["inputs"]:
                        self.assertIn(f"rawCaller {_literal(x)} {_literal(y)}", text)
                    self.assertEqual(text.count("print (I# (rawCaller "), len(case["inputs"]))

    def test_independent_signed_word_reference_vectors(self) -> None:
        for name, case in CASES.items():
            with self.subTest(case=name):
                actual_reference = tuple(_reference(x, y) for x, y in case["inputs"])
                self.assertEqual(actual_reference, case["rows"])
                self.assertTrue(all(-(1 << 63) <= row < (1 << 63) for row in actual_reference))
        self.assertEqual(CASES["left-negative"]["rows"], (-5, -24, -1))
        self.assertEqual(CASES["right-negative"]["rows"], (-1, 26, 1))
        self.assertEqual(CASES["overflow"]["rows"], (-(1 << 63), -(1 << 63), -1, 1))

    def test_input_matrix_fixture_preserves_workers_and_vector_order(self) -> None:
        case = CASES["input-matrix"]
        source = (FIXTURE_ROOT / "input-matrix/Main.hs").read_bytes()
        self.assertEqual(_sha(source), case["sha256"])
        text = source.decode("utf-8", errors="strict")
        self.assertEqual(text.count(WORKER_SOURCE), 1)
        self.assertIn("inputs :: [(Int, Int)]", text)
        vector_positions = [text.index(f"({x}, {y})") for x, y in case["inputs"]]
        self.assertEqual(vector_positions, sorted(vector_positions))
        self.assertEqual(text.count("  , ("), len(case["inputs"]) - 1)
        self.assertIn("main = mapM_ emit inputs", text)


class FrameReceiptControls(unittest.TestCase):
    """Small controls for the newly supplied receipt metadata contract."""

    def setUp(self) -> None:
        self.frame_bytes = b"frozen frame sidecar bytes"
        self.frame = {
            "entry_info": {
                "kind": "FUNCTION", "arity": 2, "words": 2, "refs": 0,
                "saved_words": 0, "saved_refs": 0,
            },
            "resume_info": {
                "kind": "RETURN_POINT", "arity": 1, "words": 1, "refs": 0,
                "saved_words": 1, "saved_refs": 0,
            },
        }
        self.receipt = {
            "class_sha256": "a" * 64,
            "emitted_class": "Main.class",
            "entry_info": copy.deepcopy(self.frame["entry_info"]),
            "non-tail-call-replay-receipt-v1": {},
            "plan_sha256": _sha(self.frame_bytes),
            "replay": {"entry_block": 1, "resume_block": 2},
            "resume_info": copy.deepcopy(self.frame["resume_info"]),
        }
        self.entry_method = {"name": "b1", "owner": "Main"}

    def test_receipt_metadata_matches_supplied_infos_and_entry_method(self) -> None:
        _assert_frame_receipt_metadata(
            self, self.receipt, self.frame, self.entry_method, self.frame_bytes)

    def test_receipt_metadata_mutants_refuse(self) -> None:
        mutants = []
        missing_info = copy.deepcopy(self.receipt)
        del missing_info["resume_info"]
        mutants.append(("missing resume Info", missing_info, self.entry_method))
        wrong_hash = copy.deepcopy(self.receipt)
        wrong_hash["plan_sha256"] = "0" * 64
        mutants.append(("wrong sidecar hash", wrong_hash, self.entry_method))
        bool_block = copy.deepcopy(self.receipt)
        bool_block["replay"]["entry_block"] = True
        mutants.append(("boolean block id", bool_block, {"name": "b1", "owner": "Main"}))
        wrong_info = copy.deepcopy(self.receipt)
        wrong_info["entry_info"]["words"] = True
        mutants.append(("wrong entry Info", wrong_info, self.entry_method))
        for label, receipt, method in mutants:
            with self.subTest(mutant=label):
                with self.assertRaises(AssertionError):
                    _assert_frame_receipt_metadata(
                        self, receipt, self.frame, method, self.frame_bytes)


class NativeIntNonTailCallPipeline(unittest.TestCase):
    """One original seven-vector frame case through native and installed paths."""

    maxDiff = 4096

    def test_input_matrix_native_first_copied_jar_and_both_body_receipt(self) -> None:
        case = CASES["input-matrix"]
        fixture = FIXTURE_ROOT / "input-matrix/Main.hs"
        source = fixture.read_bytes()
        self.assertEqual(_sha(source), case["sha256"])
        expected_rows = tuple(_reference(x, y) for x, y in case["inputs"])
        self.assertEqual(expected_rows, case["rows"])
        expected = ("\n".join(str(row) for row in expected_rows) + "\n").encode("ascii")

        pro = cli_basics._prologue(self, "int-nontail-input-matrix")
        log = pro.logdir
        work = {
            name: demo.fresh_work(self, f"int-nontail-matrix-{name}-")
            for name in ("native", "installed", "native-tmp", "native-home",
                         "jar-run-1", "jar-run-2")
        }
        native_source = work["native"] / "Main.hs"
        installed_source = work["installed"] / "Main.hs"
        native_source.write_bytes(source)
        installed_source.write_bytes(source)
        self.assertEqual(native_source.read_bytes(), source)
        self.assertEqual(installed_source.read_bytes(), source)

        native_env = demo.clean_env(tmpdir=work["native-tmp"],
                                    homedir=work["native-home"])
        native_env.pop("GHCRTS", None)
        installed_env = pro.env
        installed_env.pop("GHCRTS", None)
        self.assertNotIn("GHCRTS", native_env)
        self.assertNotIn("GHCRTS", installed_env)

        self.assertTrue(fp_negate.PINNED_GHC.is_file(), "pinned native GHC is missing")
        native_ghc_sha256 = _sha(fp_negate.PINNED_GHC.read_bytes())
        self.assertEqual(native_ghc_sha256, fp_negate.PINNED_GHC_SHA256,
                         "pinned native GHC changed")

        native_bin = work["native"] / "nontail-matrix-native"
        jar = work["installed"] / "Main.jar"
        copied_1 = work["jar-run-1"] / "Main.jar"
        copied_2 = work["jar-run-2"] / "Main.jar"
        commands = {
            "native_compile": [
                str(fp_negate.PINNED_GHC), "+RTS", "-M384m", "-RTS",
                "-O1", "-rtsopts", "Main.hs", "-o", str(native_bin),
            ],
            "native_run": [str(native_bin), "+RTS", "-M384m", "-RTS"],
            "installed_compile": [
                str(pro.cli), "+RTS", "-M384m", "-RTS", "-O1", "Main.hs",
                "-o", str(jar),
            ],
            "java_run_1": [str(pro.java), "-jar", str(copied_1)],
            "java_run_2": [str(pro.java), "-jar", str(copied_2)],
        }
        files = cli_basics._stable_files(pro)
        files.update({
            "test": Path(__file__),
            "fixture": fixture,
            "native_oracle_pipeline": Path(fp_negate.__file__),
            "installed_cli_pipeline": Path(cli_basics.__file__),
            "demo_helpers": Path(demo.__file__),
            "native_oracle_sandbox": ROOT / "scripts/jvm_sandbox.py",
            "process_group_helper": ROOT / "scripts/procgroup.py",
            "environment_helper": ROOT / "scripts/agent_env.py",
            "native_source": native_source,
            "installed_source": installed_source,
            "native_ghc": fp_negate.PINNED_GHC,
            "frame_bridge": ROOT / "jvm/compiler/src/ghcjvm/compiler/FrameBridge.java",
            "frame_codegen": ROOT / "jvm/compiler/src/ghcjvm/compiler/Codegen.java",
            "frame_plan_consumer": ROOT / "jvm/compiler/src/ghcjvm/compiler/plan/PlanFrame111.java",
            "compiler_main": ROOT / "jvm/compiler/src/ghcjvm/compiler/Main.java",
            "frame_projector": ROOT / "native-hs/plan-int-nontail-frame/IntNonTailCallFrame.hs",
            "frame_projector_family": ROOT / "native-hs/plan-int-nontail-frame/IntNonTailCallFrameFamily.hs",
            "native_plan_auto": ROOT / "native-hs/plan-auto/NativePlanAuto.hs",
            "source_to_jar": ROOT / "native-hs/native-driver/SourceToJar.hs",
        })
        bindings = cli_basics._record_inputs(self, log, files=files, commands=commands)

        # The independent native GHC oracle is the first program compile/run.
        native_compile = fp_negate._run_compiler(
            self, log, "native-compile", commands["native_compile"],
            work["native"], fp_negate.COMPILE_TIMEOUT, native_env, pro.profile,
        )
        demo.retain_build(log, "native", native_source, native_bin)
        self.assertEqual(native_compile.returncode, 0,
                         f"fresh pinned native GHC compile failed\nlog: {log}")
        self.assertTrue(native_bin.is_file(), "native oracle executable was not produced")
        native_binary_sha256 = _sha(native_bin.read_bytes())
        native_tmp_before = demo.snapshot_tree(work["native-tmp"])
        native_home_before = demo.snapshot_tree(work["native-home"])
        native = fp_negate._run_native_oracle(
            self, log, commands["native_run"], native_bin, work["native-home"])
        self.assertIsNone(native.ended, f"native run ended: {native.ended}\nlog: {log}")
        self.assertEqual((native.status, native.stdout, native.stderr),
                         (0, expected, b""),
                         f"pinned native oracle differs\nlog: {log}")
        self.assertEqual(_sha(native_bin.read_bytes()), native_binary_sha256,
                         "native oracle binary changed during execution")
        native_tmp_delta = demo.without_jvm_admin(
            demo.snapshot_tree(work["native-tmp"]) - native_tmp_before)
        native_home_delta = sorted(
            demo.snapshot_tree(work["native-home"]) - native_home_before)
        self.assertEqual((native_tmp_delta, native_home_delta), ([], []),
                         "native oracle left files in its owned tmp/home")
        (log / "native-oracle.json").write_text(json.dumps({
            "fixture_sha256": case["sha256"],
            "native_ghc_sha256": native_ghc_sha256,
            "native_binary_sha256_before_run": native_binary_sha256,
            "native_binary_sha256_after_run": _sha(native_bin.read_bytes()),
            "status": native.status,
            "stdout_sha256": _sha(native.stdout),
            "stderr_sha256": _sha(native.stderr),
            "expected_rows": expected_rows,
        }, sort_keys=True, indent=2) + "\n", encoding="utf-8")

        # The installed target consumes fresh source; acceptance requires
        # the compile-route ownership receipt in this final program JAR.
        installed = cli_basics._compile(
            self, pro, "installed-compile", commands["installed_compile"],
            work["installed"],
        )
        demo.retain_build(log, "installed", installed_source, jar)
        self.assertEqual(installed.returncode, 0,
                         f"installed native compiler failed\nlog: {log}")
        self.assertTrue(jar.is_file(), "installed compiler did not produce Main.jar")
        frame_evidence = _assert_frame_jar(self, jar, source)
        (log / "frame-ownership.json").write_text(
            json.dumps(frame_evidence, sort_keys=True, indent=2) + "\n",
            encoding="utf-8",
        )

        cli_basics._place_only_jar(self, pro, jar, copied_1)
        cli_basics._place_only_jar(self, pro, jar, copied_2)
        for index, copied in enumerate((copied_1, copied_2), start=1):
            self.assertEqual(list(copied.parent.iterdir()), [copied],
                             "copied-JAR directory must contain only Main.jar")
            before_tmp = demo.snapshot_tree(pro.tmp)
            before_home = demo.snapshot_tree(pro.home)
            run = cli_basics._run_jar(
                self, pro, f"copied-jar-{index}", commands[f"java_run_{index}"],
                copied.parent,
            )
            self.assertEqual((run.returncode, run.stdout, run.stderr),
                             (0, native.stdout, b""),
                             f"copied JAR {index} differs from native GHC\nlog: {log}")
            self.assertEqual(run.stdout, expected)
            fp_negate.shared._check_process_probe(
                self, copied.name, copied.parent, installed_env)
            self.assertEqual(list(copied.parent.iterdir()), [copied],
                             "copied-JAR run left extra files")
            tmp_delta = demo.without_jvm_admin(demo.snapshot_tree(pro.tmp) - before_tmp)
            home_delta = sorted(demo.snapshot_tree(pro.home) - before_home)
            self.assertEqual((tmp_delta, home_delta), ([], []),
                             f"copied-JAR run {index} left temp/home files")

        native_assets = sorted(
            path for path in demo.snapshot_tree(pro.tmp)
            if Path(path).name.startswith(demo.NATIVE_DIR_STEM)
        )
        self.assertEqual(native_assets, [],
                         f"JVM run left extracted native assets: {native_assets}")
        cli_basics._assert_file_bindings(self, bindings)


def _literal(value: int) -> str:
    return f"({value}#)" if value < 0 else f"{value}#"


if __name__ == "__main__":
    unittest.main()
