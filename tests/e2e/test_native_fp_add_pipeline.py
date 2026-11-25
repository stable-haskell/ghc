# SPDX-License-Identifier: Apache-2.0
"""Fresh FloatAdd/DoubleAdd acceptance through the installed native CLI.

Each leg copies its committed Haskell fixture into an external temporary
directory, compiles it with the pinned native GHC and the installed
``jvm-unknown-java25-ghc`` default route, then runs only a copied standalone
JAR twice under the existing deny-default JVM sandbox. A v1.4 plan receipt
must bind the exact source, JSTG document, plan, worker, and emitted class;
stdout alone never attributes the worker. Runtime legs loudly skip unless
the existing native-plan lease and installed command are available.
The generated JVM process inherits a 60-second CPU limit from a bounded
shell wrapper; the outer lease remains responsible for complete-tree caps.

The fixtures include NaNs. Their raw payload/sign behavior is not asserted:
after exact comparison of all non-NaN rows, the leg reports NaN qualification
as skipped until that behavior has an explicit contract. The test never
normalizes or weakens the recorded outputs.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import re
import shutil
import sys
import subprocess
import time
import unittest
import uuid
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import jvm_sandbox  # noqa: E402


def _load(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


demo = _load("source_to_jar_demo_for_fp_add", ROOT / "tests/e2e/test_source_to_jar_demo.py")
plan_mvp = _load("native_plan_mvp_for_fp_add", ROOT / "tests/e2e/test_native_plan_mvp.py")

FLOAT_FIXTURE = ROOT / "native-hs/plan/fixtures/plan-float-add/float-add/Main.hs"
DOUBLE_FIXTURE = ROOT / "native-hs/plan/fixtures/plan-double-add/double-add/Main.hs"
RECEIPT_PATH = "META-INF/ghcjvm/method-plan-receipt.json"
PLAN_PATH = "META-INF/ghcjvm/method-plan.json"
DOC_PATH = "META-INF/ghcjvm/jstg.json"
RECEIPT_KEYS = frozenset({
    "plan_receipt_schema", "worker", "source_sha256", "plan_sha256",
    "emitted_class", "class_sha256",
})
PINNED_GHC = plan_mvp.PINNED_GHC
PINNED_GHC_SHA256 = plan_mvp.PINNED_GHC_SHA256


def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _check_receipt(test: unittest.TestCase, jar: Path, source: bytes,
                   expected_ops: dict[str, int], expected_worker_op: str,
                   raw_rep: str) -> dict:
    with zipfile.ZipFile(jar) as archive:
        entries = set(archive.namelist())
        test.assertIn(RECEIPT_PATH, entries, "missing compiler-recorded plan receipt")
        test.assertIn(PLAN_PATH, entries, "missing embedded typed plan")
        test.assertIn(DOC_PATH, entries, "missing embedded compiler document")
        receipt = json.loads(archive.read(RECEIPT_PATH))
        test.assertIsInstance(receipt, dict)
        test.assertEqual(set(receipt), RECEIPT_KEYS, "unexpected plan receipt fields")
        test.assertEqual(type(receipt["plan_receipt_schema"]), int)
        test.assertEqual(receipt["plan_receipt_schema"], 1)
        test.assertEqual(receipt["source_sha256"], _sha(source))
        plan_bytes = archive.read(PLAN_PATH)
        test.assertEqual(receipt["plan_sha256"], _sha(plan_bytes))
        plan = json.loads(plan_bytes)
        worker = plan.get("worker")
        test.assertIsInstance(worker, dict)
        test.assertEqual(receipt["worker"], worker)
        document_bytes = archive.read(DOC_PATH)
        test.assertEqual(plan.get("doc_sha256"), _sha(document_bytes))
        test.assertEqual(plan.get("source_sha256"), _sha(source))
        admission = plan.get("admission")
        test.assertIsInstance(admission, dict)
        test.assertEqual(admission.get("gate"), "native-plan-v1.4")
        test.assertEqual(admission.get("worker"), worker)
        test.assertEqual(admission.get("source_sha256"), _sha(source))
        test.assertEqual(admission.get("doc_sha256"), plan.get("doc_sha256"))
        method = plan.get("method")
        test.assertIsInstance(method, dict)
        emitted = receipt["emitted_class"]
        if not isinstance(emitted, str):
            test.fail(f"invalid emitted class entry: {emitted!r}")
        test.assertTrue(emitted.endswith(".class"), f"invalid emitted class entry: {emitted!r}")
        test.assertEqual(method.get("owner"), emitted[:-6])
        test.assertIn(emitted, entries)
        test.assertEqual(receipt["class_sha256"], _sha(archive.read(emitted)))
        code = plan.get("code")
        test.assertIsInstance(code, list)
        observed: dict[str, int] = {}
        for instruction in code:
            test.assertIsInstance(instruction, dict)
            op = instruction.get("op")
            if isinstance(op, str):
                observed[op] = observed.get(op, 0) + 1
                if op in expected_ops:
                    test.assertEqual(set(instruction), {"op"},
                                     f"{op} wire record must contain only its op field")
        for op, count in expected_ops.items():
            test.assertEqual(observed.get(op, 0), count, f"wrong {op} count in typed plan")
        document = json.loads(document_bytes)
        document_op, document_identity = _check_document_worker(
            test, document, worker, expected_worker_op, raw_rep
        )
        test.assertEqual(document_op, expected_worker_op)
        link_path = method["owner"] + ".link.json"
        test.assertIn(link_path, entries, "missing compiler binding metadata for planned class")
        metadata = json.loads(archive.read(link_path))
        _check_link_binding(test, metadata, worker, document_identity, method)
        return receipt


def _check_document_worker(test: unittest.TestCase, document: object,
                           worker: object, expected_op: str,
                           raw_rep: str) -> tuple[str, dict]:
    """Bind receipt identity to one actual raw-FP direct-op document entry."""
    test.assertIsInstance(document, dict)
    test.assertIsInstance(worker, dict)
    wanted_fields = ("unit", "module", "name", "ns")
    test.assertTrue(all(isinstance(worker.get(key), str) for key in wanted_fields))
    test.assertEqual(worker.get("ns"), "v")
    matches = []
    bindings = document.get("bindings")
    test.assertIsInstance(bindings, list)
    for group in bindings:
        if not isinstance(group, dict) or group.get("kind") != "bind":
            continue
        items = group.get("binds")
        if not isinstance(items, list):
            continue
        for item in items:
            if not isinstance(item, dict):
                continue
            binder = item.get("binder")
            identity = binder.get("id") if isinstance(binder, dict) else None
            if isinstance(identity, dict) and all(
                identity.get(key) == worker.get(key) for key in wanted_fields
            ):
                matches.append((binder, item))
    test.assertEqual(len(matches), 1, "receipt worker does not identify one document binding")
    binder, item = matches[0]
    identity = binder["id"]
    test.assertEqual(identity.get("entity"), "binding")
    test.assertEqual(binder.get("reps"), ["lifted"])
    rhs = item.get("rhs")
    test.assertIsInstance(rhs, dict)
    test.assertEqual(rhs.get("kind"), "closure")
    test.assertEqual(rhs.get("update"), "reentrant")
    test.assertEqual(rhs.get("free"), [])
    test.assertEqual(rhs.get("type_reps"), [raw_rep])
    formals = rhs.get("args")
    test.assertIsInstance(formals, list)
    test.assertEqual(len(formals), 2)
    formal_ids = []
    for formal in formals:
        test.assertIsInstance(formal, dict)
        test.assertEqual(formal.get("reps"), [raw_rep])
        formal_id = formal.get("id")
        test.assertIsInstance(formal_id, dict)
        test.assertEqual(formal_id.get("entity"), "binding")
        test.assertEqual(formal_id.get("ns"), "v")
        formal_ids.append(formal_id)
    test.assertNotEqual(formal_ids[0], formal_ids[1], "worker formals are duplicated")
    body = rhs.get("body")
    test.assertIsInstance(body, dict)
    test.assertEqual(body.get("e"), "op")
    test.assertEqual(body.get("result_reps"), [raw_rep])
    operation = body.get("op")
    test.assertIsInstance(operation, dict)
    test.assertEqual(set(operation), {"k", "name"})
    test.assertEqual(operation.get("k"), "primop")
    test.assertEqual(operation.get("name"), expected_op)
    operands = body.get("args")
    test.assertIsInstance(operands, list)
    test.assertEqual(len(operands), 2)
    for operand, formal_id in zip(operands, formal_ids):
        test.assertIsInstance(operand, dict)
        test.assertEqual(set(operand), {"var"})
        test.assertEqual(operand.get("var"), formal_id,
                         "direct operation operand differs from ordered raw formal")
    return operation["name"], identity


def _check_link_binding(test: unittest.TestCase, metadata: object,
                        worker: dict, document_identity: dict,
                        method: dict) -> None:
    """Bind emitted-method metadata to the exact document full identity."""
    test.assertIsInstance(metadata, dict)
    metadata_bindings = metadata.get("bindings")
    test.assertIsInstance(metadata_bindings, list)
    worker_fields = ("unit", "module", "name", "ns")
    linked = [binding for binding in metadata_bindings
              if isinstance(binding, dict)
              and isinstance(binding.get("id"), dict)
              and all(binding["id"].get(key) == worker.get(key)
                      for key in worker_fields)]
    test.assertEqual(len(linked), 1, "emitted class metadata does not bind the receipt worker")
    test.assertEqual(linked[0]["id"], document_identity,
                     "link metadata identity differs from the selected full document identity")
    test.assertEqual(linked[0].get("kind"), "function")
    test.assertNotIn("refusal", linked[0])
    test.assertEqual("b" + str(linked[0].get("label")), method.get("name"))


def _is_nan_bits(value: int, width: int) -> bool:
    if width == 32:
        return (value & 0x7F800000) == 0x7F800000 and (value & 0x007FFFFF) != 0
    return (value & 0x7FF0000000000000) == 0x7FF0000000000000 and (value & 0x000FFFFFFFFFFFFF) != 0


def _canonical_raw_rows(test: unittest.TestCase, output: bytes, width: int,
                        label: str) -> tuple[list[bytes], list[int]]:
    test.assertTrue(output.endswith(b"\n"), f"{label}: output must end in LF")
    test.assertNotIn(b"\r", output, f"{label}: CR is not a canonical output separator")
    rows = output[:-1].split(b"\n")
    test.assertTrue(rows and all(rows), f"{label}: empty output row")
    values = []
    limit = 1 << width
    for row in rows:
        try:
            text = row.decode("ascii")
        except UnicodeDecodeError:
            test.fail(f"{label}: non-ASCII decimal row {row!r}")
        test.assertIsNotNone(re.fullmatch(r"(?:0|[1-9][0-9]*)", text),
                             f"{label}: noncanonical decimal row {row!r}")
        value = int(row, 10)
        test.assertGreaterEqual(value, 0, f"{label}: negative raw value")
        test.assertLess(value, limit, f"{label}: raw value exceeds {width}-bit range")
        values.append(value)
    return rows, values


class NativeFpAddPipeline(unittest.TestCase):
    maxDiff = None

    def _run_case(self, fixture: Path, label: str, width: int,
                  expected_ops: dict[str, int]) -> None:
        self.assertTrue(
            fixture.is_file(),
            f"{label} fixture is not integrated at {fixture}; no cached fixture or JAR is accepted",
        )
        cli = plan_mvp.need_leased(self)
        self.assertTrue(PINNED_GHC.is_file(), f"pinned native GHC missing: {PINNED_GHC}")
        self.assertEqual(_sha(PINNED_GHC.read_bytes()), PINNED_GHC_SHA256,
                         "pinned native GHC hash changed")
        source = fixture.read_bytes()
        logdir = demo.case_log(self)
        native_work = demo.fresh_work(self, f"fp-{label}-native-")
        jvm_work = demo.fresh_work(self, f"fp-{label}-jvm-")
        native_tmp = demo.fresh_work(self, f"fp-{label}-native-tmp-")
        native_home = demo.fresh_work(self, f"fp-{label}-native-home-")
        jvm_tmp = demo.fresh_work(self, f"fp-{label}-jvm-tmp-")
        jvm_home = demo.fresh_work(self, f"fp-{label}-jvm-home-")
        (native_work / "Main.hs").write_bytes(source)
        (jvm_work / "Main.hs").write_bytes(source)

        native_bin = native_work / f"{label}-native"
        native_env = demo.clean_env(tmpdir=native_tmp, homedir=native_home)
        native_compile = demo.run_child(
            self, logdir, "native-compile",
            [str(PINNED_GHC), "+RTS", "-M384m", "-RTS", "-O1", "-rtsopts",
             "Main.hs", "-o", str(native_bin)],
            native_work, demo.COMPILE_TIMEOUT, native_env,
        )
        demo.retain_build(logdir, "native-compile", native_work / "Main.hs", native_bin)
        self.assertEqual(native_compile.returncode, 0, f"native GHC compile failed; log: {logdir}")
        self.assertTrue(native_bin.is_file(), "native executable missing after successful compile")
        native_run = jvm_sandbox.launch(
            [str(native_bin), "+RTS", "-M384m", "-RTS"],
            readable=jvm_sandbox.native_inputs(native_bin), jdk=None,
            timeout=float(demo.RUN_TIMEOUT), cpu_seconds=60,
            env_extra={"HOME": str(native_home)},
        )
        demo.write_run_log(logdir, "native-run",
                           argv=[str(native_bin), "+RTS", "-M384m", "-RTS"], cwd=native_work,
                           returncode=native_run.status, stdout=native_run.stdout,
                           stderr=native_run.stderr)
        self.assertIsNone(native_run.ended, f"native run ended: {native_run.ended}")
        self.assertEqual(native_run.status, 0, f"native run failed; log: {logdir}")
        self.assertEqual(native_run.stderr, b"", f"native stderr; log: {logdir}")

        jar = jvm_work / f"{label}.jar"
        env = demo.clean_env(tmpdir=jvm_tmp, homedir=jvm_home)
        compiled = demo.run_child(
            self, logdir, "installed-compile", [cli, "Main.hs", "-o", str(jar)],
            jvm_work, demo.COMPILE_TIMEOUT, env,
        )
        demo.retain_build(logdir, "installed-compile", jvm_work / "Main.hs", jar)
        self.assertEqual(compiled.returncode, 0, f"installed compile failed; log: {logdir}")
        self.assertTrue(jar.is_file(), f"standalone JAR missing; log: {logdir}")
        expected_worker_op = "plusFloat#" if width == 32 else "+##"
        raw_rep = "float" if width == 32 else "double"
        _check_receipt(self, jar, source, expected_ops, expected_worker_op, raw_rep)

        copied_dir = demo.fresh_work(self, f"fp-{label}-jar-copy-")
        marker = f"{label}-{uuid.uuid4().hex}.jar"
        copied = copied_dir / marker
        shutil.copy2(jar, copied)
        self.assertEqual(_sha(copied.read_bytes()), _sha(jar.read_bytes()))
        java = demo.resolve_java()
        env = demo.clean_env(tmpdir=jvm_tmp, homedir=jvm_home)
        process_cleanup_owed = None
        if shutil.which("pgrep") is None:
            process_cleanup_owed = "pgrep not on PATH"
        else:
            bash = shutil.which("bash")
            self.assertIsNotNone(bash, "pgrep is present; positive control requires bash")
            assert bash is not None
            sleep = "/bin/sleep"
            self.assertTrue(os.path.isfile(sleep) and os.access(sleep, os.X_OK),
                            f"positive control requires executable {sleep}")
            control = subprocess.Popen(
                [bash, "-c", f'exec -a "$0" {sleep} 120', marker + "-control"],
                cwd=str(copied_dir), env=env, stdin=subprocess.DEVNULL,
                stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
                start_new_session=True,
            )
            detected = False
            try:
                deadline = time.monotonic() + 15.0
                while time.monotonic() < deadline:
                    probe_ok, matches = demo.pgrep_marker(marker)
                    if not probe_ok:
                        process_cleanup_owed = str(matches)
                        break
                    assert isinstance(matches, list)
                    if str(control.pid) in matches:
                        detected = True
                        break
                    if control.poll() is not None:
                        break
                    time.sleep(0.2)
                live_at_detection = control.poll() is None
            finally:
                control_status = demo.kill_group_and_reap(control)
            if process_cleanup_owed is None:
                self.assertTrue(live_at_detection, "owned process positive control exited early")
                self.assertTrue(detected, "pgrep did not detect live owned marker control")
                self.assertIsNotNone(control_status, "owned process positive control was not reaped")
                gone_ok, gone = demo.pgrep_marker(marker)
                self.assertTrue(gone_ok, f"pgrep failed after positive control: {gone}")
                self.assertEqual(gone, [], "owned marker control remains after terminate and reap")
        outputs = []
        launch_leaks = []
        for index in range(2):
            tmp_before = demo.snapshot_tree(jvm_tmp)
            home_before = demo.snapshot_tree(jvm_home)
            argv = [java, "-jar", str(copied)]
            sandboxed = demo.sandboxed_argv(
                self, logdir, f"jvm-run-{index + 1}", argv, copied_dir, env
            )
            bounded_argv = [
                "/bin/sh", "-c",
                'ulimit -t "$1" || exit 125; shift; exec "$@"',
                "fp-add-cpu-limit", "60", *sandboxed,
            ]
            run = demo.run_child(
                self, logdir, f"jvm-run-{index + 1}", bounded_argv, copied_dir,
                demo.RUN_TIMEOUT, env,
            )
            self.assertEqual(run.returncode, 0, f"JVM run failed; log: {logdir}")
            self.assertEqual(run.stderr, b"", f"JVM stderr; log: {logdir}")
            new_tmp = demo.without_jvm_admin(demo.snapshot_tree(jvm_tmp) - tmp_before)
            new_home = sorted(demo.snapshot_tree(jvm_home) - home_before)
            launch_leaks.append({"tmp": new_tmp, "home": new_home})
            self.assertEqual(new_tmp, [], f"JVM launch left TMPDIR entries: {new_tmp}; log: {logdir}")
            self.assertEqual(new_home, [], f"JVM launch left HOME entries: {new_home}; log: {logdir}")
            outputs.append(run.stdout)
        native_lines, parsed_native = _canonical_raw_rows(self, native_run.stdout, width, "native")
        jvm_rows = [_canonical_raw_rows(self, output, width, f"JVM launch {i + 1}")
                    for i, output in enumerate(outputs)]
        for i, (rows, _) in enumerate(jvm_rows):
            self.assertEqual(len(rows), len(native_lines),
                             f"JVM launch {i + 1} native/JVM row count differs")
        nan_rows = [i for i, value in enumerate(parsed_native) if _is_nan_bits(value, width)]
        for index in nan_rows:
            for launch_index, (_, values) in enumerate(jvm_rows):
                self.assertTrue(_is_nan_bits(values[index], width),
                                f"JVM launch {launch_index + 1} row {index} is not NaN when native is")
        comparable = [i for i in range(len(parsed_native)) if i not in nan_rows]
        for launch_index, (rows, _) in enumerate(jvm_rows):
            self.assertEqual([rows[i] for i in comparable],
                             [native_lines[i] for i in comparable],
                             f"JVM launch {launch_index + 1} raw output differs on non-NaN rows")
        if process_cleanup_owed is None:
            marker_ok, marker_matches = demo.pgrep_marker(marker)
            self.assertTrue(marker_ok, f"pgrep failed after successful positive control: {marker_matches}")
            self.assertEqual(marker_matches, [],
                             f"owned Java process remains after both launches: {marker_matches}")
        else:
            print(f"[fp-add] process cleanup OWED to outer observer: {process_cleanup_owed}", flush=True)
        native_assets = sorted(
            path for path in demo.snapshot_tree(jvm_tmp)
            if Path(path).name.startswith(demo.NATIVE_DIR_STEM)
        )
        self.assertEqual(native_assets, [], f"extracted native assets remain: {native_assets}")
        (logdir / "comparison.json").write_text(json.dumps({
            "fixture": str(fixture), "source_sha256": _sha(source),
            "pinned_ghc": str(PINNED_GHC), "pinned_ghc_sha256": PINNED_GHC_SHA256,
            "flags": ["-O1"], "nan_rows_unqualified": nan_rows,
            "compared_non_nan_rows": comparable, "two_launch_owned_dir_deltas": launch_leaks,
            "owned_process_matches": marker_matches if process_cleanup_owed is None else None,
            "process_cleanup_owed": process_cleanup_owed,
            "extracted_native_asset_dirs": native_assets,
        }, sort_keys=True, indent=2) + "\n", encoding="utf-8")
        if nan_rows or process_cleanup_owed:
            reasons = []
            if nan_rows:
                reasons.append(f"NaN raw-bit rows {nan_rows} remain unqualified by contract")
            if process_cleanup_owed:
                reasons.append(f"process cleanup remains OWED ({process_cleanup_owed})")
            self.skipTest("matched non-NaN rows; " + "; ".join(reasons))

    def test_float_add_fresh_pipeline(self) -> None:
        self._run_case(FLOAT_FIXTURE, "float-add", 32,
                      {"int_bits_to_float": 2, "fadd": 1,
                       "float_to_raw_int_bits": 1, "i2l": 1, "land": 1})

    def test_double_add_fresh_pipeline(self) -> None:
        self._run_case(DOUBLE_FIXTURE, "double-add", 64,
                      {"long_bits_to_double": 2, "dadd": 1,
                       "double_to_raw_long_bits": 1})


if __name__ == "__main__":
    unittest.main()
