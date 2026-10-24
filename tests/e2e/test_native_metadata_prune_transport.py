# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Private S1 native metadata planning acceptance; actual execution UNRUN.

Select NativeMetadataPruneTransport.test_round_trip or test_refusals separately
under the existing admitted whole-tree controller. By default both start with the original
repository Hello, copied outside the checkout, and a fresh pinned native oracle
BEFORE installed compilation. Fresh mode uses no cached programs. Neither mode
builds tools, forces plans or claims installed --prune completion. Missing setup
FAILS before children; a lease marker is only a prerequisite, never admission
proof. The external controller still owns
CPU/RSS/process/log/disk/work/cleanup bounds and stops on unknown census state.

Required test-only inputs: GHC_JVM_NATIVE_PLAN_LEASED=1, GHC_JVM_DEMO_CMD,
GHC_JVM_TEST_COMPILER_PROFILE, GHC_JVM_METADATA_PRUNE_HELPER (native executable),
and GHC_JVM_METADATA_PRUNE_CLASSPATH (JSON array of absolute compiler/RTS/provider
JAR paths containing the private MetadataArchive and production validator).
The selected install's jdk-home.txt is authoritative; no ambient Java fallback.
The caller-bound profile must confine ALL compiler/tool children exactly once
and admit their bound inputs plus owned scratch. Guest launches use the existing
deny-default sandbox and cleanup helpers. No new supervisor or profile builder.

Flow: original Linker attestation -> export -> native plan -> apply to STAGED ->
mandatory staged Linker validation -> unchanged Python oracle parity -> two
copied-only-JAR launches. Apply's structural success is NOT semantic admission:
a mechanically valid root-drop plan must fail production postvalidation.
All phase commands/raw captures and transport/source/tool digests are retained,
including on failure. Original inputs are rehashed in finally. Python is an
independent test oracle, never a production compiler dependency.

Optional test-only carry mode: GHC_JVM_METADATA_PRUNE_PREPARED_INPUTS names a
bounded manifest, externally hash-bound by the controller, and
GHC_JVM_METADATA_PRUNE_PREPARED_SHA256 supplies its exact digest. This carries
only a recorded successful compilation/oracle/attestation/export prefix from
an incomplete prior case. It is not fresh compiler qualification or admission.
The historical native-run profile was not retained: its actual command and
bound sandbox implementation remain evidence, never an invented profile hash.
The current bound profile applies to newly executed tools. Complete export/ZIP
attribution and every subsequent assertion still execute; native planning also
executes unless the completed-component receipt below is supplied.

A current-producer manifest may additionally bind a completed native-plan
receipt. That receipt proves only the earlier helper component returned zero
on the same export; its old Java classpath is not a planner dependency. The
current prefix still requires exact current dependencies. Reused plans are
copied into owned work and parsed again, with primary-plan counters explicitly
reporting zero new runs/one carried run. No failed whole case becomes a PASS.

Pure controls use small synthetic metadata/archives, never actual compiled
evidence. All GHC/Java/native-helper/capture/JAR legs remain UNRUN until admitted.
"""
from __future__ import annotations

import copy
import hashlib
import importlib.util
import io
import json
import os
import re
import shutil
import struct
import sys
import unittest
import uuid
import warnings
import zipfile
from pathlib import Path
from types import SimpleNamespace
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]


def _load(name, path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


common = _load("common_for_metadata_transport", ROOT / "tests/e2e/test_native_fp_negate_pipeline.py")
oracle = _load("oracle_for_metadata_transport", ROOT / "scripts/prune_executable_metadata.py")
demo, shared = common.demo, common.shared
MiB = 1024 * 1024
FILE_CAP, DOC_CAP, DECODED_CAP, LINK_CAP = 64 * MiB, 32 * MiB, 64 * MiB, 4096
JAR_CAP, ENTRY_CAP, PAYLOAD_CAP, TOTAL_CAP = 128 * MiB, 65536, 64 * MiB, 256 * MiB
ENTRY = "META-INF/ghcjvm/entry.json"
COUNTS = ("modules", "original_bindings", "kept_bindings", "original_static_defs", "kept_static_defs")
FORMAT = "ghc-jvm-metadata-prune-"
HELPER_ENV, CP_ENV = "GHC_JVM_METADATA_PRUNE_HELPER", "GHC_JVM_METADATA_PRUNE_CLASSPATH"
PREPARED_ENV = "GHC_JVM_METADATA_PRUNE_PREPARED_INPUTS"
PREPARED_SHA_ENV = "GHC_JVM_METADATA_PRUNE_PREPARED_SHA256"
PREPARED_CAP = 1024 * 1024
# Exact original S1 acceptance source that produced the retained prefix.
PREPARED_PRODUCER_SHA = "afa70d4cfb474689ab2921237098c7033099875700e6e2f22a2ddfaa967a01c0"
PREPARED_CURRENT_PRODUCER_SHA = "d8aa7c13d8b8103b4be633815f142ea1efd3a3f2b7ac8129008a090b5d51005d"
PREPARED_PHASES = ("native-compile", "native-run", "installed-compile", "original-validate", "export")
FIXTURE = ROOT / "tests/e2e/fixtures/source-to-jar-demo/hello/Main.hs"


def _hash_file(path):
    digest = hashlib.sha256()
    with path.open("rb") as stream:
        for block in iter(lambda: stream.read(65536), b""):
            digest.update(block)
    return digest.hexdigest()


def _binding(path):
    path = path.resolve(strict=True)
    if not path.is_file():
        raise ValueError(f"not a regular bound input: {path}")
    return {"path": str(path), "sha256": _hash_file(path)}


def _carry_binding(value):
    if (not isinstance(value, dict) or set(value) != {"path", "sha256"}
            or not isinstance(value["path"], str) or not Path(value["path"]).is_absolute()
            or any(c in value["path"] for c in "\0\r\n")
            or ".." in Path(value["path"]).parts
            or not isinstance(value["sha256"], str)
            or re.fullmatch(r"[0-9a-f]{64}", value["sha256"]) is None):
        raise ValueError("invalid prepared file binding")
    return value


def _read_carry(value, cap, materialize=True):
    value = _carry_binding(value)
    path = Path(value["path"])
    if (path.is_symlink() or path.resolve(strict=True) != path
            or not path.is_file() or path.stat().st_size > cap):
        raise ValueError("prepared file changed, aliased or oversized: " + str(path))
    digest, chunks, size = hashlib.sha256(), [], 0
    with path.open("rb") as stream:
        while True:
            block = stream.read(min(65536, cap - size + 1))
            if not block:
                break
            size += len(block)
            if size > cap:
                raise ValueError("prepared file exceeds its read bound")
            digest.update(block)
            if materialize:
                chunks.append(block)
    if digest.hexdigest() != value["sha256"]:
        raise ValueError("prepared file digest changed: " + str(path))
    return b"".join(chunks) if materialize else None


def _verify_prepared(value, current, read=None):
    """Validate a closed completed-prefix receipt, without starting any child.

    File bindings originate in the external controller, not in a prior whole
    test PASS. The read argument keeps literal controls free of filesystem IO.
    """
    read = _read_carry if read is None else read
    keys = {"format", "version", "origin_root", "native_run_profile", "files", "phases"}
    if (not isinstance(value, dict) or set(value) not in (keys, keys | {"native_plan"})
            or value["format"] != "ghc-jvm-metadata-prune-prepared"
            or type(value["version"]) is not int or value["version"] != 1
            or value["native_run_profile"] != "not-retained"):
        raise ValueError("invalid prepared manifest envelope")
    origin = value["origin_root"]
    if (not isinstance(origin, str) or not Path(origin).is_absolute()
            or any(c.isspace() or c == "\0" for c in origin) or ".." in Path(origin).parts):
        raise ValueError("invalid prepared original work path")
    origin = Path(origin)
    limits = {"inputs": PREPARED_CAP, "producer_test": PREPARED_CAP, "profile": PREPARED_CAP,
              "native_source": PREPARED_CAP, "installed_source": PREPARED_CAP,
              "native_program": JAR_CAP, "original": JAR_CAP, "export": FILE_CAP}
    files, phases = value["files"], value["phases"]
    if (not isinstance(files, dict) or set(files) != set(limits)
            or not isinstance(phases, dict) or set(phases) != set(PREPARED_PHASES)):
        raise ValueError("missing prepared files or successful-prefix records")
    data = {}
    for name, cap in limits.items():
        _carry_binding(files[name])
        data[name] = read(files[name], cap, name not in ("native_program", "original", "export"))
    inputs = json.loads(data["inputs"], object_pairs_hook=shared._unique_json_object)
    old = inputs.get("files") if isinstance(inputs, dict) else None
    if (not isinstance(old, dict) or set(old) != set(current)
            or type(inputs.get("source_count")) is not int or inputs["source_count"] != 1
            or inputs.get("cpu_seconds") != 60 or inputs.get("compile_timeout") != common.COMPILE_TIMEOUT
            or inputs.get("tool_timeout") != 120):
        raise ValueError("prepared input receipt does not describe the supported prefix")
    for name, bound in old.items():
        _carry_binding(bound)
        if name not in ("test", "profile") and bound["sha256"] != current[name]["sha256"]:
            raise ValueError("prepared dependency changed: " + name)
    producer = old["test"]["sha256"]
    if (producer not in (PREPARED_PRODUCER_SHA, PREPARED_CURRENT_PRODUCER_SHA)
            or files["producer_test"]["sha256"] != producer
            or files["profile"]["sha256"] != old["profile"]["sha256"]
            or inputs.get("source") != old["fixture"]["path"]):
        raise ValueError("prepared producer, original profile or source binding changed")
    if "native_plan" in value:
        if producer != PREPARED_CURRENT_PRODUCER_SHA:
            raise ValueError("completed plan requires the current prepared producer")
        _carry_binding(value["native_plan"])
    for name in ("native_source", "installed_source"):
        if files[name]["sha256"] != current["fixture"]["sha256"] or data[name] != demo.HELLO_SRC.encode():
            raise ValueError("prepared source differs from the original fixture")
    captures = {}
    for name in PREPARED_PHASES:
        row = phases[name]
        if not isinstance(row, dict) or set(row) != {"command", "stdout", "stderr"}:
            raise ValueError("missing prepared phase capture: " + name)
        raw = {key: read(_carry_binding(bound), PREPARED_CAP) for key, bound in row.items()}
        match = re.fullmatch(rb"([^\n]+)\nreturncode: 0\ncwd: ([^\n]+)\nstdout_bytes: ([0-9]+)\nstderr_bytes: ([0-9]+)\n", raw["command"])
        if (match is None or int(match[3]) != len(raw["stdout"]) or int(match[4]) != len(raw["stderr"])
                or raw["stderr"]):
            raise ValueError("prepared phase did not complete successfully: " + name)
        captures[name] = (match[1].decode("utf-8"), match[2].decode("utf-8"), raw["stdout"])
    native, original = origin / "native/native", origin / "installed/Main.jar"
    java = [old["java"]["path"], "-Xmx1g", "-XX:ActiveProcessorCount=4",
            "-Djava.io.tmpdir=" + str(origin / "tmp"), "-cp",
            os.pathsep.join(old[f"classpath-{i}"]["path"] for i in range(len([k for k in old if k.startswith("classpath-")]))) ]
    def wrapped(argv):
        return " ".join(common._limited([common.jvm_sandbox.SANDBOX_EXEC, "-f", old["profile"]["path"], *argv]))
    expected = {
        "native-compile": (wrapped([old["ghc"]["path"], "+RTS", "-M384m", "-RTS", "-O1", "-rtsopts", "Main.hs", "-o", str(native)]), str(origin / "native")),
        "installed-compile": (" ".join(common._limited([old["cli"]["path"], "+RTS", "-M384m", "-RTS", "-O1", "Main.hs", "-o", str(original)])), str(origin / "installed")),
        "original-validate": (wrapped([*java, "ghcjvm.rts.PrePruneValidate", "--jar", str(original)]), str(origin / "stage")),
        "export": (wrapped([*java, "ghcjvm.compiler.prune.MetadataArchive", "export", "--program", str(original), "--validated-sha256", files["original"]["sha256"], "--out", str(origin / "stage/export.json")]), str(origin / "stage"))}
    for name, command in expected.items():
        if captures[name][:2] != command:
            raise ValueError("prepared phase command differs: " + name)
    command, cwd, observed = captures["native-run"]
    run = Path(cwd).parent
    if (Path(cwd).name != "work" or run.parent != origin.parent
            or re.fullmatch(r"ghc-jvm-run-[A-Za-z0-9_-]+", run.name) is None
            or command != " ".join([common.jvm_sandbox.SANDBOX_EXEC, "-f", str(run / "profile.sb"), str(native), "+RTS", "-M384m", "-RTS"])
            or observed != demo.HELLO_OUT or captures["export"][2]):
        raise ValueError("prepared native oracle or quiet export changed")
    attestation = json.loads(captures["original-validate"][2], object_pairs_hook=shared._unique_json_object)
    if (not isinstance(attestation, dict) or attestation.get("validated") is not True
            or attestation.get("jar") != str(original)
            or attestation.get("sha256") != files["original"]["sha256"]):
        raise ValueError("prepared original attestation does not bind the retained JAR")
    return observed


def _verify_completed_plan(value, current, exported, read=None):
    """Verify one completed helper component, not its enclosing failed case."""
    read = _read_carry if read is None else read
    if (not isinstance(value, dict) or set(value) != {"format", "version", "origin_root", "files"}
            or value["format"] != "ghc-jvm-metadata-prune-completed-plan"
            or type(value["version"]) is not int or value["version"] != 1):
        raise ValueError("invalid completed-plan receipt")
    origin = value["origin_root"]
    if (not isinstance(origin, str) or not Path(origin).is_absolute()
            or any(c.isspace() or c == "\0" for c in origin) or ".." in Path(origin).parts):
        raise ValueError("invalid completed-plan original work path")
    origin = Path(origin)
    names = {"inputs", "producer_test", "profile", "helper", "export", "plan", "phases",
             "command", "stdout", "stderr"}
    files = value["files"]
    if not isinstance(files, dict) or set(files) != names:
        raise ValueError("missing completed-plan evidence")
    data = {}
    for name, bound in files.items():
        cap = JAR_CAP if name == "helper" else FILE_CAP if name in ("export", "plan") else PREPARED_CAP
        data[name] = read(_carry_binding(bound), cap, name not in ("helper", "export", "plan"))
    inputs = json.loads(data["inputs"], object_pairs_hook=shared._unique_json_object)
    old = inputs.get("files") if isinstance(inputs, dict) else None
    # Deliberately do not compare Java/classpath/CLI/GHC here: this component
    # invokes only the exact native helper. The current P13 prefix above keeps
    # its ALL-dependency comparison, including the changed Java adapter.
    dependencies = ("helper", "fixture", "common", "sandbox", "sandbox_exec", "shell", "procgroup",
                    "environment", "oracle", "canonical")
    if not isinstance(old, dict) or any(name not in old or name not in current for name in dependencies):
        raise ValueError("completed-plan input receipt is incomplete")
    for name in dependencies:
        if _carry_binding(old[name])["sha256"] != current[name]["sha256"]:
            raise ValueError("completed-plan dependency changed: " + name)
    if (files["helper"]["sha256"] != current["helper"]["sha256"]
            or files["export"]["sha256"] != exported["sha256"]
            or _carry_binding(old.get("test"))["sha256"] != PREPARED_CURRENT_PRODUCER_SHA
            or files["producer_test"]["sha256"] != PREPARED_CURRENT_PRODUCER_SHA
            or files["profile"]["sha256"] != _carry_binding(old.get("profile"))["sha256"]):
        raise ValueError("completed-plan helper/export/producer/profile binding differs")
    exported_path, plan_path = origin / "stage/export.json", origin / "stage/plan.json"
    argv = [old["helper"]["path"], "--export", str(exported_path), "--out", str(plan_path)]
    actual = common._limited([common.jvm_sandbox.SANDBOX_EXEC, "-f", old["profile"]["path"], *argv])
    record = " ".join(actual) + f"\nreturncode: 0\ncwd: {origin / 'stage'}\nstdout_bytes: 0\nstderr_bytes: 0\n"
    if data["command"] != record.encode() or data["stdout"] != b"" or data["stderr"] != b"":
        raise ValueError("completed native-plan command/status/streams differ")
    phases = json.loads(data["phases"], object_pairs_hook=shared._unique_json_object)
    if not isinstance(phases, list) or any(not isinstance(row, dict) for row in phases):
        raise ValueError("invalid completed-plan phase records")
    selected = [row for row in phases if row.get("phase") == "native-plan"]
    digests = [row for row in phases if row.get("phase") == "transport-digests"]
    if len(selected) != 1 or len(digests) != 1:
        raise ValueError("missing or duplicate completed native-plan phase")
    completed, hashes = selected[0], digests[0]
    empty_sha = hashlib.sha256(b"").hexdigest()
    if (completed.get("state") != "returned" or type(completed.get("returncode")) is not int
            or completed["returncode"] != 0 or completed.get("argv") != argv
            or completed.get("cwd") != str(origin / "stage")
            or completed.get("stdout_sha256") != empty_sha or completed.get("stderr_sha256") != empty_sha
            or hashes.get("export") != {"path": str(exported_path), "sha256": files["export"]["sha256"]}
            or hashes.get("plan") != {"path": str(plan_path), "sha256": files["plan"]["sha256"]}):
        raise ValueError("native-plan phase did not complete with the bound output")
    return files["plan"]


def _prepared_settings(environ):
    path, digest = environ.get(PREPARED_ENV), environ.get(PREPARED_SHA_ENV)
    if path is None and digest is None:
        return None
    if not path or not digest:
        raise ValueError("prepared manifest requires its external SHA256 binding")
    return _carry_binding({"path": path, "sha256": digest})


def _source_evidence(mode):
    if mode not in ("fresh", "carried"):
        raise ValueError("unknown metadata-prune input mode")
    fresh = mode == "fresh"
    return {"input_mode": mode, "source_count": int(fresh), "native_observations": int(fresh),
            "carried_source_count": int(not fresh), "carried_native_observations": int(not fresh)}


def _planner_evidence(mode):
    if mode not in ("executed", "carried"):
        raise ValueError("unknown primary native-plan mode")
    return {"primary_plan_mode": mode, "primary_plan_new_runs": int(mode == "executed"),
            "primary_plan_carried_runs": int(mode == "carried")}


def _encode(value):
    return oracle._canonical(value).encode("utf-8")


def _bounded(path, cap):
    if path.is_symlink() or not path.is_file() or path.stat().st_size > cap:
        raise ValueError(f"not a bounded regular output: {path}")
    with path.open("rb") as stream:
        raw = stream.read(cap + 1)
    if len(raw) > cap:
        raise ValueError("output grew past byte cap")
    return raw


def _owned_file(path, root):
    if (path.is_symlink() or not path.is_file() or path.resolve(strict=True) != path
            or not path.is_relative_to(root)):
        raise ValueError(f"not a canonical owned regular output: {path}")
    return path


def _transport(raw, kind, sha):
    """Independent evidence checks; the real tools still parse their inputs."""
    if len(raw) > FILE_CAP:
        raise ValueError("transport byte cap")
    value = oracle._parse_canonical(raw, kind)
    keys = {"format", "version", "program_sha256", "links", "entry" if kind == "export" else "counts"}
    if (not isinstance(value, dict) or set(value) != keys
            or value["format"] != FORMAT + kind or type(value["version"]) is not int
            or value["version"] != 1 or value["program_sha256"] != sha
            or re.fullmatch(r"[0-9a-f]{64}", sha) is None):
        raise ValueError("wrong transport envelope/SHA/version type")
    links = value["links"]
    if not isinstance(links, list) or len(links) > LINK_CAP:
        raise ValueError("link count/type")
    documents, paths = [], set()
    if kind == "export":
        documents.append(value["entry"])
    for row in links:
        if (not isinstance(row, dict) or set(row) != {"path", "metadata"}
                or not isinstance(row["path"], str) or not row["path"].endswith(".link.json")
                or row["path"] in paths):
            raise ValueError("link path/coverage")
        oracle._safe_name(row["path"])
        paths.add(row["path"])
        documents.append(row["metadata"])
    total = 0
    for text in documents:
        if not isinstance(text, str):
            raise ValueError("inner document is not STRING")
        encoded = text.encode("utf-8", "strict")
        total += len(encoded)
        if len(encoded) > DOC_CAP or total > DECODED_CAP:
            raise ValueError("decoded UTF-8 byte cap")
        oracle._parse_canonical(encoded, "inner metadata")
    if kind == "export":
        entry = oracle._parse_canonical(value["entry"].encode(), "entry")
        if (not isinstance(entry, dict) or type(entry.get("schema")) is not int
                or entry["schema"] != 1 or entry.get("io") is not True):
            raise ValueError("entry schema must be numeric 1 and io true")
        oracle._entry_root(value["entry"].encode())
    else:
        counts = value["counts"]
        if not isinstance(counts, dict) or set(counts) != set(COUNTS):
            raise ValueError("count keys")
        for count in counts.values():
            if (not isinstance(count, str) or len(count) > 20
                    or re.fullmatch(r"0|[1-9][0-9]*", count) is None
                    or int(count) >= 1 << 64):
                raise ValueError("count must be canonical unsigned-64 decimal STRING")
    return value


def _success(result, *, quiet=True):
    if result.returncode != 0 or (quiet and (result.stdout != b"" or result.stderr != b"")):
        raise AssertionError(f"phase failed/dirty: rc={result.returncode}, stdout={result.stdout!r}, stderr={result.stderr!r}")


def _attestation(result, jar):
    _success(result, quiet=False)
    if result.stderr:
        raise AssertionError("production validator diagnostics on success")
    value = json.loads(result.stdout, object_pairs_hook=shared._unique_json_object)
    if (not isinstance(value, dict) or value.get("validated") is not True
            or value.get("jar") != str(jar) or value.get("sha256") != _hash_file(jar)):
        raise AssertionError("attestation does not bind actual original/staged bytes")
    return value["sha256"]


def _settings(environ):
    # Fail before creating scratch or launching even a Java version probe.
    if environ.get("GHC_JVM_NATIVE_PLAN_LEASED") != "1":
        raise ValueError("existing admitted controller required; marker alone is not proof")
    names = ("GHC_JVM_DEMO_CMD", common.PROFILE_ENV, HELPER_ENV)
    values = [environ.get(name, "") for name in names]
    if any(not v or not Path(v).is_absolute() or any(c in v for c in "\0\r\n") for v in values):
        raise ValueError("absolute installed CLI, compiler profile and native helper required")
    try:
        cp = json.loads(environ.get(CP_ENV, ""))
    except (ValueError, TypeError) as exc:
        raise ValueError("classpath must be a JSON array of absolute JAR paths") from exc
    if (not isinstance(cp, list) or not cp
            or any(not isinstance(p, str) or not Path(p).is_absolute()
                   or any(c in p for c in "\0\r\n" + os.pathsep) for p in cp)
            or len(set(cp)) != len(cp)):
        raise ValueError("classpath must contain unique absolute safe paths")
    return (*map(Path, values), tuple(map(Path, cp)))


def _native_file(test, path):
    test.assertTrue(path.is_file() and os.access(path, os.X_OK), str(path))
    with path.open("rb") as stream:
        test.assertIn(stream.read(4), (b"\xcf\xfa\xed\xfe", b"\xfe\xed\xfa\xcf", b"\x7fELF"),
                      "native executable required; no script/Java substitute")


def _archive_manifest(source):
    """Stream payload hashes, including opaque assets, without retaining them."""
    if isinstance(source, Path) and source.stat().st_size > JAR_CAP:
        raise ValueError("source JAR byte cap")
    with zipfile.ZipFile(source) as jar:
        infos = jar.infolist()
        names = [info.filename for info in infos]
        if len(infos) > ENTRY_CAP or len(names) != len(set(names)):
            raise ValueError("entry count/duplicate ZIP name")
        rows, total = [], 0
        for info in infos:
            oracle._safe_name(info.filename)
            digest, size = hashlib.sha256(), 0
            with jar.open(info) as stream:
                while True:
                    block = stream.read(min(65536, PAYLOAD_CAP - size + 1))
                    if not block:
                        break
                    size += len(block)
                    total += len(block)
                    if size > PAYLOAD_CAP or total > TOTAL_CAP:
                        raise ValueError("actual inflated payload cap")
                    digest.update(block)
            if size != info.file_size:
                raise ValueError("payload size mismatch")
            rows.append((info.filename, info.compress_type, info.date_time, info.comment, size, digest.hexdigest()))
        return jar.comment, rows


def _parity(original, staged, reference):
    comment, before = _archive_manifest(original)
    after_comment, after = _archive_manifest(staged)
    reference_comment, expected = _archive_manifest(reference)
    if comment != after_comment or comment != reference_comment or len(before) != len(after) or len(before) != len(expected):
        raise AssertionError("archive comment/count differs")
    for old, actual, wanted in zip(before, after, expected):
        if old[:4] != actual[:4] or old[:4] != wanted[:4]:
            raise AssertionError("archive order/name/method/time/comment differs")
        if actual[4:] != wanted[4:]:
            raise AssertionError(f"complete payload differs from independent oracle: {old[0]}")
        if not old[0].endswith(".link.json") and actual[4:] != old[4:]:
            raise AssertionError(f"opaque/entry/class/native/license payload changed: {old[0]}")
    return {"entries": len(before), "link_documents": sum(r[0].endswith(".link.json") for r in before)}


class _Case:
    """Test composition only; every child uses the maintained process helper."""
    def __init__(self, test):
        self.test = test
        cli, profile, helper, classpath = _settings(os.environ)
        self.cli, self.profile, self.helper = (p.resolve(strict=True) for p in (cli, profile, helper))
        self.cp = tuple(p.resolve(strict=True) for p in classpath)
        _native_file(test, self.cli)
        _native_file(test, self.helper)
        test.assertTrue(self.profile.is_file())
        for path in self.cp:
            test.assertTrue(path.is_file())
        test.assertEqual(_hash_file(common.PINNED_GHC), common.PINNED_GHC_SHA256)
        test.assertEqual(FIXTURE.read_text(), demo.HELLO_SRC)
        self.log = demo.case_log(test)
        self.root = demo.fresh_work(test, "metadata-prune-transport-")
        self.work = {}
        for name in ("native", "installed", "stage", "tmp", "home", "native-tmp", "native-home", "copy"):
            self.work[name] = self.root / name
            self.work[name].mkdir()
        self.env = demo.clean_env(tmpdir=self.work["tmp"], homedir=self.work["home"])
        self.env.pop("GHCRTS", None)
        self.native_env = demo.clean_env(tmpdir=self.work["native-tmp"], homedir=self.work["native-home"])
        self.native_env.pop("GHCRTS", None)
        record = self.cli.parent.parent / "libexec/ghc-jvm/jdk-home.txt"
        recorded = Path(_bounded(record, 4096).decode("utf-8").rstrip("\n"))
        test.assertTrue(recorded.is_absolute())
        self.java = (recorded / "bin/java").resolve(strict=True)
        test.assertTrue(self.java.is_file() and os.access(self.java, os.X_OK))
        release = recorded.resolve(strict=True) / "release"
        test.assertRegex(release.read_text(), r'(?m)^JAVA_VERSION="25(?:\.|\")')
        files = {"test": Path(__file__), "fixture": FIXTURE, "cli": self.cli, "helper": self.helper,
                 "profile": self.profile, "ghc": common.PINNED_GHC, "java": self.java,
                 "jdk_record": record, "jdk_release": release, "common": Path(common.__file__),
                 "oracle": Path(oracle.__file__), "demo": Path(demo.__file__),
                 "tree": Path(common.tree_helpers.__file__), "shared": Path(shared.__file__),
                 "canonical": Path(common.canonical.__file__), "plan": Path(common.plan_mvp.__file__),
                 "sandbox": Path(common.jvm_sandbox.__file__), "procgroup": ROOT / "scripts/procgroup.py",
                 "environment": ROOT / "scripts/agent_env.py", "shell": Path("/bin/sh"),
                 "sandbox_exec": Path(common.jvm_sandbox.SANDBOX_EXEC)}
        files.update({f"classpath-{i}": path for i, path in enumerate(self.cp)})
        # Bind every installed resource, not only executable/compiler bytes.
        resources = self.cli.parent.parent / "libexec/ghc-jvm"
        files.update({"installed/" + str(p.relative_to(resources)): p
                      for p in resources.rglob("*") if p.is_file()})
        self.bindings = {name: _binding(path) for name, path in files.items()}
        self.phases = []
        self.products = {}
        test.addCleanup(self.finalize)
        self.jvm = [str(self.java), "-Xmx1g", "-XX:ActiveProcessorCount=4",
                    "-Djava.io.tmpdir=" + str(self.work["tmp"]), "-cp", os.pathsep.join(map(str, self.cp))]
        mode = "carried" if _prepared_settings(os.environ) else "fresh"
        (self.log / "inputs.json").write_text(json.dumps({"files": self.bindings,
            **_source_evidence(mode), "source": str(FIXTURE), "qualification": "private S1 only",
            "cpu_seconds": 60, "compile_timeout": common.COMPILE_TIMEOUT,
            "tool_timeout": 120, "controller": "externally admitted; env marker is prerequisite only"}, indent=2) + "\n")

    def finalize(self):
        # Runs before fresh_work's removal, including when a phase asserts.
        for label, path in self.products.items():
            if path.exists() or path.is_symlink():
                _owned_file(path, self.root)
            demo.retain_build(self.log, label, path)
        (self.log / "phases.json").write_text(json.dumps(self.phases, indent=2) + "\n")
        (self.log / "bindings.final.json").write_text(json.dumps(self.bindings, indent=2) + "\n")
        for name, bound in self.bindings.items():
            self.test.assertEqual(_binding(Path(bound["path"])), bound, f"bound input changed: {name}")

    def tool(self, label, argv, *, expected=0, quiet=True, cwd=None, env=None, timeout=120):
        cwd = cwd or self.work["stage"]
        self.phases.append({"phase": label, "argv": argv, "cwd": str(cwd), "state": "started",
                            "capture_prefix": str(self.log / label)})
        print(f"[metadata-prune] {label}: starting", flush=True)
        result = common._run_compiler(self.test, self.log, label, argv, cwd, timeout,
                                      env or self.env, self.profile)
        self.phases[-1].update(returncode=result.returncode, stdout_sha256=common._sha(result.stdout),
                               stderr_sha256=common._sha(result.stderr), state="returned")
        if expected == 0:
            _success(result, quiet=quiet)
        else:
            self.test.assertEqual(result.returncode, expected, label)
            self.test.assertEqual(result.stdout, b"")
            self.test.assertNotEqual(result.stderr, b"", "refusal must be diagnostic")
        print(f"[metadata-prune] {label}: returned {result.returncode}", flush=True)
        return result

    def archive(self, label, mode, jar, out, sha, plan=None, *, expected=0):
        argv = [*self.jvm, "ghcjvm.compiler.prune.MetadataArchive", mode,
                "--program", str(jar), "--validated-sha256", sha]
        if plan is not None:
            argv += ["--plan", str(plan)]
        argv += ["--out", str(out)]
        return self.tool(label, argv, expected=expected)

    def validate(self, label, jar, *, success=True):
        _owned_file(jar, self.root)
        result = self.tool(label, [*self.jvm, "ghcjvm.rts.PrePruneValidate", "--jar", str(jar)],
                           expected=0 if success else 3, quiet=False)  # Abi.EXIT_LINK, not crash/load/timeout.
        return _attestation(result, jar) if success else None

    def fresh(self):
        prepared = _prepared_settings(os.environ)
        self.input_mode = "carried" if prepared else "fresh"
        if prepared is not None:
            return self.carried(prepared)
        test = self.test
        source = FIXTURE.read_bytes()
        for name in ("native", "installed"):
            path = self.work[name] / "Main.hs"
            path.write_bytes(source)
            self.bindings[name + "-source"] = _binding(path)
            self.products[name + "-source"] = path
        native = self.work["native"] / "native"
        self.products["native-program"] = native
        self.tool("native-compile", [str(common.PINNED_GHC), "+RTS", "-M384m", "-RTS", "-O1", "-rtsopts",
                  "Main.hs", "-o", str(native)], quiet=False, cwd=self.work["native"],
                  env=self.native_env, timeout=common.COMPILE_TIMEOUT)
        observed = common._run_native_oracle(test, self.log, [str(native), "+RTS", "-M384m", "-RTS"],
                                             native, self.work["native-home"])
        test.assertEqual((observed.ended, observed.status, observed.stdout, observed.stderr),
                         (None, 0, demo.HELLO_OUT, b""))
        self.original = self.work["installed"] / "Main.jar"
        self.products["original"] = self.original
        self.tool("installed-compile", [str(self.cli), "+RTS", "-M384m", "-RTS", "-O1", "Main.hs", "-o", str(self.original)],
                  quiet=False, cwd=self.work["installed"], timeout=common.COMPILE_TIMEOUT)
        _owned_file(self.original, self.root)
        self.bindings["original"] = _binding(self.original)
        self.sha = self.validate("original-validate", self.original)
        self.export = self.work["stage"] / "export.json"
        self.products["export"] = self.export
        self.archive("export", "export", self.original, self.export, self.sha)
        return self.plan_export(observed.stdout)

    def carried(self, prepared):
        raw = _read_carry(prepared, PREPARED_CAP)
        value = json.loads(raw, object_pairs_hook=shared._unique_json_object)
        expected = _verify_prepared(value, self.bindings)
        if "native_plan" in value:
            receipt = value["native_plan"]
            proof = json.loads(_read_carry(receipt, PREPARED_CAP), object_pairs_hook=shared._unique_json_object)
            self.completed_plan = _verify_completed_plan(proof, self.bindings, value["files"]["export"])
            self.completed_plan_receipt = receipt
            self.bindings["completed-plan-receipt"] = receipt
            self.bindings.update({"completed-plan/" + name: bound for name, bound in proof["files"].items()})
        self.bindings["prepared-manifest"] = prepared
        for name, bound in value["files"].items():
            self.bindings["prepared/" + name] = bound
        for name, row in value["phases"].items():
            for role, bound in row.items():
                self.bindings["prepared/" + name + "/" + role] = bound
        files = value["files"]
        self.original, self.export = self.work["installed"] / "Main.jar", self.work["stage"] / "export.json"
        copies = (("native_source", self.work["native"] / "Main.hs", "native-source"),
                  ("installed_source", self.work["installed"] / "Main.hs", "installed-source"),
                  ("original", self.original, "original"), ("export", self.export, "export"))
        for name, target, label in copies:
            if target.exists() or target.is_symlink():
                raise ValueError("prepared copy destination already exists")
            shutil.copy2(files[name]["path"], target)
            _owned_file(target, self.root)
            self.test.assertEqual(_hash_file(target), files[name]["sha256"], "prepared copy changed: " + name)
            self.products[label] = target
            self.bindings[label] = _binding(target)
        self.sha = files["original"]["sha256"]
        self.phases.append({"phase": "carried-prefix", "state": "validated",
            "manifest": prepared, "origin_root": value["origin_root"],
            "completed_prefix": list(PREPARED_PHASES), "original_case": "incomplete",
            "historical_native_run_profile": "not-retained",
            "historical_compiler_profile": files["profile"], "current_profile": self.bindings["profile"]})
        return self.plan_export(expected)

    def plan_export(self, expected):
        test = self.test
        self.export_value = _transport(_bounded(self.export, FILE_CAP), "export", self.sha)
        # Exact export->actual ZIP attribution, not just a self-consistent plan.
        with zipfile.ZipFile(self.original) as jar:
            test.assertEqual(self.export_value["entry"].encode(), jar.read(ENTRY))
            paths = [i.filename for i in jar.infolist() if i.filename.endswith(".link.json")]
            test.assertEqual([r["path"] for r in self.export_value["links"]], paths)
            for row in self.export_value["links"]:
                test.assertEqual(row["metadata"].encode(), jar.read(row["path"]))
        self.plan = self.work["stage"] / "plan.json"
        self.products["plan"] = self.plan
        self.obtain_plan()
        self.plan_value = _transport(_bounded(self.plan, FILE_CAP), "plan", self.sha)
        test.assertEqual([r["path"] for r in self.plan_value["links"]], paths)
        self.phases.append({"phase": "transport-digests", "export": _binding(self.export), "plan": _binding(self.plan)})
        self.bindings["export"] = _binding(self.export)
        self.bindings["plan"] = _binding(self.plan)
        return expected

    def obtain_plan(self):
        bound = getattr(self, "completed_plan", None)
        if bound is None:
            self.tool("native-plan", [str(self.helper), "--export", str(self.export), "--out", str(self.plan)])
            self.planner_mode = "executed"
            return
        if self.plan.exists() or self.plan.is_symlink():
            raise ValueError("carried plan destination already exists")
        shutil.copy2(bound["path"], self.plan)
        _owned_file(self.plan, self.root)
        self.test.assertEqual(_hash_file(self.plan), bound["sha256"], "carried native plan changed")
        self.planner_mode = "carried"
        self.phases.append({"phase": "carried-native-plan", "state": "validated",
            "receipt": self.completed_plan_receipt, "source": bound, "component_returncode": 0,
            "original_case": "incomplete", "new_run": False, "output": _binding(self.plan)})


class NativeMetadataPruneTransport(unittest.TestCase):
    def test_round_trip(self):
        case = _Case(self)
        expected = case.fresh()
        staged = case.work["stage"] / "pruned.jar"
        case.products["staged"] = staged
        case.archive("apply", "apply", case.original, staged, case.sha, case.plan)
        staged_sha = case.validate("staged-validate", staged)  # Never optional.
        reference = case.work["stage"] / "oracle.jar"
        case.products["python-reference"] = reference
        stats = oracle.prune_program_jar(case.original, reference, validated_sha256=case.sha)
        self.assertEqual(case.plan_value["counts"], {key: str(stats[key]) for key in COUNTS})
        parity = _parity(case.original, staged, reference)
        case.phases.append({"phase": "independent-python-oracle", "call": "prune_program_jar",
                            "source": _binding(case.original), "reference": _binding(reference), "stats": stats})
        copied = case.work["copy"] / ("pruned-" + uuid.uuid4().hex + ".jar")
        shutil.copy2(staged, copied)
        self.assertEqual(_hash_file(copied), staged_sha)
        self.assertEqual(list(case.work["copy"].iterdir()), [copied])
        shared._check_process_probe(self, copied.name, case.work["copy"], case.env)
        outputs = []
        for number in (1, 2):
            before_tmp, before_home = demo.snapshot_tree(case.work["tmp"]), demo.snapshot_tree(case.work["home"])
            argv = [str(case.java), "-Xmx1g", "-XX:ActiveProcessorCount=4", "-jar", str(copied)]
            wrapped = demo.sandboxed_argv(self, case.log, f"jar-{number}", argv, case.work["copy"], case.env)
            result = demo.run_child(self, case.log, f"jar-{number}", common._limited(wrapped),
                                    case.work["copy"], demo.RUN_TIMEOUT, case.env)
            self.assertEqual((result.returncode, result.stdout, result.stderr), (0, expected, b""))
            self.assertEqual(demo.without_jvm_admin(demo.snapshot_tree(case.work["tmp"]) - before_tmp), [])
            self.assertEqual(demo.snapshot_tree(case.work["home"]) - before_home, set())
            ok, pids = demo.pgrep_marker(copied.name)
            self.assertTrue(ok, str(pids))
            self.assertEqual(pids, [])
            self.assertEqual(_hash_file(copied), staged_sha)
            self.assertEqual(_hash_file(staged), staged_sha)
            outputs.append(common._sha(result.stdout))
        self.assertEqual(list(case.work["copy"].iterdir()), [copied])
        self.assertFalse([p for p in demo.snapshot_tree(case.work["tmp"]) if Path(p).name.startswith(demo.NATIVE_DIR_STEM)])
        (case.log / "outcome.json").write_text(json.dumps({**_source_evidence(case.input_mode), **_planner_evidence(case.planner_mode),
            "copied_launches": 2, "stdout_sha256": outputs, "staged": _binding(staged),
            "original": _binding(case.original), "parity": parity,
            "mandatory_staged_validation": True, "scope": "S1 private transport; not installed prune completion"}, indent=2) + "\n")

    def test_refusals(self):
        case = _Case(self)
        case.fresh()
        root = case.work["stage"]

        def refused(label, *, jar=None, sha=None, value=None, mode="apply", expected=1):
            output = root / (label + ".out")
            plan = case.plan
            if value is not None:
                plan = root / (label + ".plan.json")
                plan.write_bytes(_encode(value))
                case.products[label + "-plan"] = plan
            case.archive(label, mode, jar or case.original, output, sha or case.sha,
                         plan if mode == "apply" else None, expected=expected)
            self.assertFalse(output.exists() or output.is_symlink(), label + " wrote output")

        refused("bad-sha", sha="0" * 64, mode="export")
        self.assertGreater(len(case.plan_value["links"]), 1, "reordering witness requires two actual link documents")
        for label, mutate in _plan_mutants():
            value = copy.deepcopy(case.plan_value)
            mutate(value)
            refused(label, value=value)
        schema = copy.deepcopy(case.export_value)
        for label, mutate in (("wrapper-bool", lambda v: v.update(version=True)),
                              ("entry-bool", _entry_bool)):
            value = copy.deepcopy(schema)
            mutate(value)
            exported = root / (label + ".export.json")
            exported.write_bytes(_encode(value))
            output = root / (label + ".native-plan")
            case.products[label + "-export"] = exported
            case.tool(label, [str(case.helper), "--export", str(exported), "--out", str(output)], expected=1)
            self.assertFalse(output.exists())
        for label in ("duplicate", "unsafe", "unused-crc", "library"):
            bad = root / (label + ".jar")
            _mutate_jar(case.original, bad, label)
            case.products[label + "-jar"] = bad
            refused(label, jar=bad, sha=_hash_file(bad), mode="export")
        # A known, unkeyable static record is opaque even if unreachable. Add
        # it only to an owned adversarial JAR, validate that JAR with the real
        # Linker, and prove apply refuses deleting it. Never modify the source
        # program, original archive or independent oracle.
        opaque_jar, opaque_export = root / "opaque.jar", root / "opaque.export.json"
        _mutate_jar(case.original, opaque_jar, "opaque")
        opaque_sha = case.validate("opaque-original-validate", opaque_jar)
        case.bindings["opaque-original"] = _binding(opaque_jar)
        case.products.update({"opaque-original": opaque_jar, "opaque-export": opaque_export})
        case.archive("opaque-export", "export", opaque_jar, opaque_export, opaque_sha)
        opaque_plan = root / "opaque.plan.json"
        case.products["opaque-plan"] = opaque_plan
        case.tool("opaque-native-plan", [str(case.helper), "--export", str(opaque_export), "--out", str(opaque_plan)])
        bad = _transport(_bounded(opaque_plan, FILE_CAP), "plan", opaque_sha)
        removed = False
        for row in bad["links"]:
            doc = json.loads(row["metadata"])
            if isinstance(doc.get("static_defs"), list) and "opaque-sentinel" in doc["static_defs"]:
                doc["static_defs"].remove("opaque-sentinel")
                row["metadata"] = oracle._canonical(doc)
                removed = True
                break
        self.assertTrue(removed, "native planner lost opaque static row before apply")
        bad["counts"]["kept_static_defs"] = str(int(bad["counts"]["kept_static_defs"]) - 1)
        changed = root / "opaque-deletion.plan.json"
        changed.write_bytes(_encode(bad))
        case.products["opaque-deletion-plan"] = changed
        output = root / "opaque-deletion.jar"
        case.archive("opaque-deletion", "apply", opaque_jar, output, opaque_sha, changed, expected=1)
        self.assertFalse(output.exists())
        # Both existing output and source alias must preserve the prior bytes.
        for mode in ("export", "apply"):
            occupied = root / (mode + "-occupied")
            occupied.write_bytes(b"caller data\n")
            before = _binding(occupied)
            case.archive(mode + "-occupied", mode, case.original, occupied, case.sha,
                         case.plan if mode == "apply" else None, expected=1)
            self.assertEqual(_binding(occupied), before)
            case.archive(mode + "-alias", mode, case.original, case.original, case.sha,
                         case.plan if mode == "apply" else None, expected=1)
        # Do not incorrectly expect the structural adapter to prove graph roots.
        root_drop = _root_drop(case.plan_value)
        plan = root / "root-drop.plan.json"
        plan.write_bytes(_encode(root_drop))
        staged = root / "root-drop.jar"
        case.products.update({"root-drop-plan": plan, "root-drop-stage": staged})
        case.archive("root-drop-apply", "apply", case.original, staged, case.sha, plan)
        case.validate("root-drop-postvalidate", staged, success=False)
        (case.log / "outcome.json").write_text(json.dumps({**_source_evidence(case.input_mode), **_planner_evidence(case.planner_mode), "refusal_selector": True,
            "root_drop_structurally_applied": True, "root_drop_postvalidation_refused": True,
            "copied_launches": 0}, indent=2) + "\n")


def _entry_bool(value):
    entry = oracle._parse_canonical(value["entry"].encode(), "entry")
    entry["schema"] = True
    value["entry"] = oracle._canonical(entry)


def _plan_mutants():
    return (("plan-bool", lambda v: v.update(version=True)),
            ("numeric-count", lambda v: v["counts"].update(modules=1)),
            ("leading-zero-count", lambda v: v["counts"].update(modules="01")),
            ("overflow-count", lambda v: v["counts"].update(modules=str(1 << 64))),
            ("wrong-count", lambda v: v["counts"].update(kept_bindings=str(int(v["counts"]["kept_bindings"]) + 1))),
            ("extra-path", lambda v: v["links"].append(copy.deepcopy(v["links"][0]))),
            ("reverse-paths", lambda v: v["links"].reverse()),
            ("opaque-change", _change_opaque))


def _change_opaque(value):
    row = value["links"][0]
    doc = oracle._parse_canonical(row["metadata"].encode(), "link")
    doc["module"] += "Changed"
    row["metadata"] = oracle._canonical(doc)


def _root_drop(value):
    value = copy.deepcopy(value)
    for row in value["links"]:
        doc = oracle._parse_canonical(row["metadata"].encode(), "link")
        doc["bindings"] = []
        # Preserve unkeyable static rows exactly (and all non-array values).
        if isinstance(doc.get("static_defs"), list):
            doc["static_defs"] = [r for r in doc["static_defs"]
                if not isinstance(r, dict) or not isinstance(r.get("id"), dict) or not r["id"]]
        row["metadata"] = oracle._canonical(doc)
    value["counts"]["kept_bindings"] = "0"
    value["counts"]["kept_static_defs"] = str(sum(len(json.loads(r["metadata"]).get("static_defs", []))
        for r in value["links"] if isinstance(json.loads(r["metadata"]).get("static_defs"), list)))
    return value


def _mutate_jar(original, output, mode):
    # Owned adversarial fixtures only; original and independent oracle unchanged.
    with zipfile.ZipFile(original) as src, zipfile.ZipFile(output, "w") as dst:
        dst.comment = src.comment
        opaque_doc = None
        for info in src.infolist():
            if mode == "library" and info.filename == ENTRY:
                continue
            copied = copy.copy(info)
            payload = src.read(info)
            if mode == "opaque" and opaque_doc is None and info.filename.endswith(".link.json"):
                doc = oracle._parse_canonical(payload, "link")
                # An isolated unreferenced module avoids poisoning the
                # firstVisit scan of any reachable static's defining module.
                # Original Linker validation is still required, not assumed.
                opaque_doc = {"format": doc["format"], "version": doc["version"],
                    "rts_abi": doc["rts_abi"], "unit": "main", "module": "MetadataPruneOpaqueProbe",
                    "class": "hs/main/MetadataPruneOpaqueProbe", "imports": [], "statics": [],
                    "constructors": [], "bindings": [], "static_defs": ["opaque-sentinel"]}
            dst.writestr(copied, payload)
        if mode == "opaque":
            if opaque_doc is None or "MetadataPruneOpaqueProbe.link.json" in src.namelist():
                raise ValueError("cannot add isolated opaque fixture")
            dst.writestr("MetadataPruneOpaqueProbe.link.json", _encode(opaque_doc))
        if mode in ("duplicate", "unsafe"):
            with warnings.catch_warnings():
                warnings.simplefilter("ignore", UserWarning)
                dst.writestr(src.infolist()[0].filename if mode == "duplicate" else "../outside", b"bad")
        if mode == "unused-crc":
            dst.writestr("META-INF/licenses/unused-probe.txt", b"UNUSED opaque payload\n", compress_type=zipfile.ZIP_STORED)
    if mode == "unused-crc":
        with zipfile.ZipFile(output) as jar:
            info = jar.getinfo("META-INF/licenses/unused-probe.txt")
            offset = info.header_offset
        with output.open("r+b") as stream:
            stream.seek(offset)
            header = stream.read(30)
            name_len, extra_len = struct.unpack_from("<HH", header, 26)
            stream.seek(offset + 30 + name_len + extra_len)
            stream.write(b"X")  # Leave original CRC/size headers deliberately wrong.


def _samples():
    identity = {"entity": "binding", "module": ":Main", "name": "main", "ns": "v", "unit": "main"}
    entry = {"schema": 1, "io": True, "entry": identity, "declaring_module": "Main"}
    doc = {"format": "ghc-jvm-link", "version": 2, "module": "Main", "rts_abi": "test-only",
           "constructors": [], "bindings": [{"id": identity, "refs": []}], "static_defs": ["opaque", {"unkeyable": True}]}
    links = [{"path": "Main.link.json", "metadata": oracle._canonical(doc)}]
    export = {"format": FORMAT + "export", "version": 1, "program_sha256": "a" * 64,
              "entry": oracle._canonical(entry), "links": copy.deepcopy(links)}
    plan = {"format": FORMAT + "plan", "version": 1, "program_sha256": "a" * 64,
            "links": links, "counts": dict(zip(COUNTS, ("1", "1", "1", "2", "2")))}
    return export, plan


class MetadataPruneTransportControls(unittest.TestCase):
    """No children, filesystem writes, compiled evidence or qualification."""
    def prepared_sample(self):
        # Literal virtual files only. The exact producer-source digest is a
        # fixture binding; actual disk hashing is tested separately below.
        payloads = {}
        def bound(name, raw, digest=None):
            path = "/prepared/" + name
            payloads[path] = raw
            return {"path": path, "sha256": digest or hashlib.sha256(raw).hexdigest()}
        current = {name: bound(name, name.encode()) for name in
                   ("test", "profile", "cli", "helper", "ghc", "java", "oracle", "sandbox", "classpath-0",
                    "common", "procgroup", "environment", "canonical", "shell", "sandbox_exec")}
        current["fixture"] = bound("fixture", demo.HELLO_SRC.encode())
        old = copy.deepcopy(current)
        old["test"] = bound("producer.py", b"original acceptance", PREPARED_PRODUCER_SHA)
        old["profile"] = bound("old-profile", b"old profile")
        origin = Path("/previous/scratch/tmp/metadata-prune-transport-case")
        files = {"producer_test": old["test"], "profile": old["profile"],
                 "native_source": bound("native.hs", demo.HELLO_SRC.encode()),
                 "installed_source": bound("installed.hs", demo.HELLO_SRC.encode()),
                 "native_program": bound("native", b"native program"),
                 "original": bound("original.jar", b"original JAR"),
                 "export": bound("export.json", b"export transport")}
        inputs = {"files": old, "source": old["fixture"]["path"], "source_count": 1,
                  "cpu_seconds": 60, "compile_timeout": 300, "tool_timeout": 120}
        files["inputs"] = bound("inputs.json", json.dumps(inputs).encode())
        native, original = str(origin / "native/native"), str(origin / "installed/Main.jar")
        # Frozen existing command-log format, including the real CPU wrapper.
        prefix = ['/bin/sh', '-c', 'ulimit -t "$1" || exit 125; shift; exec "$@"',
                  'sized-int-predicate-cpu-limit', '60']
        def command(args, sandbox=True):
            return " ".join(prefix + (["/usr/bin/sandbox-exec", "-f", old["profile"]["path"]] if sandbox else []) + args)
        java = [old["java"]["path"], "-Xmx1g", "-XX:ActiveProcessorCount=4",
                "-Djava.io.tmpdir=" + str(origin / "tmp"), "-cp", old["classpath-0"]["path"]]
        attested = json.dumps({"validated": True, "jar": original, "sha256": files["original"]["sha256"]}).encode() + b"\n"
        run = origin.parent / "ghc-jvm-run-case"
        rows = {
            "native-compile": (command([old["ghc"]["path"], "+RTS", "-M384m", "-RTS", "-O1", "-rtsopts", "Main.hs", "-o", native]), origin / "native", b"compiled\n"),
            "native-run": (" ".join(["/usr/bin/sandbox-exec", "-f", str(run / "profile.sb"), native, "+RTS", "-M384m", "-RTS"]), run / "work", demo.HELLO_OUT),
            "installed-compile": (command([old["cli"]["path"], "+RTS", "-M384m", "-RTS", "-O1", "Main.hs", "-o", original], False), origin / "installed", b"linked\n"),
            "original-validate": (command([*java, "ghcjvm.rts.PrePruneValidate", "--jar", original]), origin / "stage", attested),
            "export": (command([*java, "ghcjvm.compiler.prune.MetadataArchive", "export", "--program", original, "--validated-sha256", files["original"]["sha256"], "--out", str(origin / "stage/export.json")]), origin / "stage", b"")}
        phases = {}
        for name, (argv, cwd, stdout) in rows.items():
            record = f"{argv}\nreturncode: 0\ncwd: {cwd}\nstdout_bytes: {len(stdout)}\nstderr_bytes: 0\n".encode()
            phases[name] = {"command": bound(name + ".command", record),
                            "stdout": bound(name + ".stdout", stdout), "stderr": bound(name + ".stderr", b"")}
        value = {"format": "ghc-jvm-metadata-prune-prepared", "version": 1, "origin_root": str(origin),
                 "native_run_profile": "not-retained", "files": files, "phases": phases}
        def read(binding, cap, materialize=True):
            raw = payloads[binding["path"]]
            if len(raw) > cap:
                raise ValueError("virtual file exceeds cap")
            return raw if materialize else None
        return value, current, payloads, read

    def completed_sample(self):
        value, current, payloads, read = self.prepared_sample()
        def bound(name, raw):
            path = "/completed/" + name
            payloads[path] = raw
            return {"path": path, "sha256": hashlib.sha256(raw).hexdigest()}
        inputs = json.loads(payloads[value["files"]["inputs"]["path"]])
        inputs["files"]["test"]["sha256"] = PREPARED_CURRENT_PRODUCER_SHA
        value["files"]["producer_test"]["sha256"] = PREPARED_CURRENT_PRODUCER_SHA
        payloads[value["files"]["inputs"]["path"]] = json.dumps(inputs).encode()
        old = copy.deepcopy(inputs["files"])
        # A different old Java adapter cannot invalidate a helper-only result;
        # the current successful prefix above still binds the current adapter.
        old["classpath-0"]["sha256"] = "c" * 64
        origin = Path("/previous-plan/scratch/tmp/metadata-prune-transport-case")
        exported, planned = str(origin / "stage/export.json"), str(origin / "stage/plan.json")
        argv = [old["helper"]["path"], "--export", exported, "--out", planned]
        wrapped = common._limited([common.jvm_sandbox.SANDBOX_EXEC, "-f", old["profile"]["path"], *argv])
        files = {"inputs": bound("inputs", json.dumps({"files": old}).encode()),
                 "producer_test": copy.deepcopy(value["files"]["producer_test"]),
                 "profile": copy.deepcopy(value["files"]["profile"]),
                 "helper": copy.deepcopy(old["helper"]), "export": copy.deepcopy(value["files"]["export"]),
                 "plan": bound("plan", b"literal plan bytes"),
                 "command": bound("command", (" ".join(wrapped) + f"\nreturncode: 0\ncwd: {origin / 'stage'}\nstdout_bytes: 0\nstderr_bytes: 0\n").encode()),
                 "stdout": bound("stdout", b""), "stderr": bound("stderr", b"")}
        phases = [{"phase": "native-plan", "state": "returned", "returncode": 0, "argv": argv,
                   "cwd": str(origin / "stage"), "stdout_sha256": common._sha(b""), "stderr_sha256": common._sha(b"")},
                  {"phase": "transport-digests", "export": {"path": exported, "sha256": files["export"]["sha256"]},
                   "plan": {"path": planned, "sha256": files["plan"]["sha256"]}}]
        files["phases"] = bound("phases", json.dumps(phases).encode())
        proof = {"format": "ghc-jvm-metadata-prune-completed-plan", "version": 1,
                 "origin_root": str(origin), "files": files}
        value["native_plan"] = bound("receipt", json.dumps(proof).encode())
        return value, current, payloads, read, proof

    def test_current_prefix_and_completed_component_have_separate_dependencies(self):
        value, current, payloads, read, proof = self.completed_sample()
        self.assertEqual(_verify_prepared(value, current, read), demo.HELLO_OUT)
        self.assertEqual(_verify_completed_plan(proof, current, value["files"]["export"], read), proof["files"]["plan"])
        changed = copy.deepcopy(current)
        changed["classpath-0"]["sha256"] = "b" * 64
        with self.assertRaisesRegex(ValueError, "prepared dependency changed: classpath-0"):
            _verify_prepared(value, changed, read)
        # No equality between a previous profile and the newly bound profile.
        changed = copy.deepcopy(current)
        changed["profile"]["sha256"] = "e" * 64
        self.assertEqual(_verify_prepared(value, changed, read), demo.HELLO_OUT)
        self.assertEqual(_verify_completed_plan(proof, changed, value["files"]["export"], read), proof["files"]["plan"])
        legacy, legacy_current, _, legacy_read = self.prepared_sample()
        legacy["native_plan"] = value["native_plan"]
        with self.assertRaisesRegex(ValueError, "current prepared producer"):
            _verify_prepared(legacy, legacy_current, legacy_read)

    def test_completed_plan_refuses_missing_evidence_and_binding_drift_before_child(self):
        value, current, payloads, read, proof = self.completed_sample()
        mutants = [lambda p: p.update(version=True), lambda p: p["files"].pop("stdout"),
                   lambda p: p.update(origin_root="/previous/../wrong"),
                   lambda p: p["files"]["producer_test"].update(sha256="b" * 64),
                   lambda p: p["files"]["helper"].update(sha256="b" * 64),
                   lambda p: p["files"]["profile"].update(sha256="b" * 64),
                   lambda p: p["files"]["export"].update(sha256="b" * 64),
                   lambda p: p["files"]["plan"].update(sha256="b" * 64)]
        for mutate in mutants:
            bad = copy.deepcopy(proof)
            mutate(bad)
            with self.subTest(mutation=mutate), mock.patch.object(common, "_run_compiler") as child, self.assertRaises(ValueError):
                _verify_completed_plan(bad, current, value["files"]["export"], read)
            child.assert_not_called()
        for name in ("helper", "fixture", "common", "sandbox", "sandbox_exec", "shell", "procgroup", "environment", "oracle", "canonical"):
            changed = copy.deepcopy(current)
            changed[name]["sha256"] = "b" * 64
            with self.subTest(dependency=name), self.assertRaisesRegex(ValueError, "dependency changed"):
                _verify_completed_plan(proof, changed, value["files"]["export"], read)
        for name in ("helper", "profile", "test"):
            path = proof["files"]["inputs"]["path"]
            old = json.loads(payloads[path])
            old["files"][name]["sha256"] = "b" * 64
            with self.subTest(old_binding=name), mock.patch.dict(payloads, {path: json.dumps(old).encode()}), self.assertRaises(ValueError):
                _verify_completed_plan(proof, current, value["files"]["export"], read)

    def test_completed_plan_refuses_nonzero_noisy_or_incomplete_component_records(self):
        value, current, payloads, read, proof = self.completed_sample()
        for role, change in (("command", lambda b: b.replace(b"returncode: 0", b"returncode: 1")),
                             ("command", lambda b: b.replace(b"--export", b"--wrong")),
                             ("command", lambda b: b.replace(b"old-profile", b"wrong-profile")),
                             ("command", lambda b: b + b"\n"),
                             ("stdout", lambda b: b"noise"), ("stderr", lambda b: b"warning")):
            path = proof["files"][role]["path"]
            with self.subTest(role=role, change=change), mock.patch.dict(payloads, {path: change(payloads[path])}), self.assertRaises(ValueError):
                _verify_completed_plan(proof, current, value["files"]["export"], read)
        phase_path = proof["files"]["phases"]["path"]
        mutations = [lambda p: p.pop(), lambda p: p.append(copy.deepcopy(p[0])),
                     lambda p: p[0].update(state="started"), lambda p: p[0].update(returncode=True),
                     lambda p: p[0].update(returncode=1), lambda p: p[0].update(argv=["/other"]),
                     lambda p: p[0].update(stdout_sha256="b" * 64),
                     lambda p: p[1]["export"].update(sha256="b" * 64),
                     lambda p: p[1]["plan"].update(sha256="b" * 64)]
        for mutate in mutations:
            phases = json.loads(payloads[phase_path])
            mutate(phases)
            with self.subTest(mutation=mutate), mock.patch.dict(payloads, {phase_path: json.dumps(phases).encode()}), self.assertRaises(ValueError):
                _verify_completed_plan(proof, current, value["files"]["export"], read)

    def test_plan_acquisition_copies_completed_component_without_new_run(self):
        case = object.__new__(_Case)
        case.test, case.root, case.plan = self, Path("/owned"), Path("/owned/stage/plan.json")
        case.export, case.helper, case.phases = Path("/owned/stage/export.json"), Path("/helper"), []
        case.completed_plan = {"path": "/bound/plan", "sha256": "a" * 64}
        case.completed_plan_receipt = {"path": "/bound/proof", "sha256": "b" * 64}
        with mock.patch.object(Path, "exists", return_value=False), mock.patch.object(Path, "is_symlink", return_value=False), \
                mock.patch.object(shutil, "copy2") as copying, mock.patch(__name__ + "._owned_file"), \
                mock.patch(__name__ + "._hash_file", return_value="a" * 64), \
                mock.patch(__name__ + "._binding", return_value={"path": str(case.plan), "sha256": "a" * 64}), \
                mock.patch.object(case, "tool") as child:
            case.obtain_plan()
        copying.assert_called_once_with("/bound/plan", case.plan)
        child.assert_not_called()
        self.assertEqual(_planner_evidence(case.planner_mode), {"primary_plan_mode": "carried",
            "primary_plan_new_runs": 0, "primary_plan_carried_runs": 1})
        self.assertEqual(case.phases[0]["phase"], "carried-native-plan")
        self.assertFalse(case.phases[0]["new_run"])
        self.assertEqual(case.phases[0]["original_case"], "incomplete")
        with mock.patch.object(Path, "exists", return_value=True), mock.patch.object(case, "tool") as child, self.assertRaises(ValueError):
            case.obtain_plan()
        child.assert_not_called()
        del case.completed_plan
        with mock.patch.object(case, "tool") as child:
            case.obtain_plan()
        child.assert_called_once_with("native-plan", ["/helper", "--export", str(case.export), "--out", str(case.plan)])
        self.assertEqual(_planner_evidence(case.planner_mode)["primary_plan_new_runs"], 1)
        with self.assertRaises(ValueError):
            _planner_evidence("assumed-success")

    def test_carried_prefix_binds_proof_and_refuses_it_before_copy_or_child(self):
        value, current, payloads, read, proof = self.completed_sample()
        manifest = {"path": "/bound/manifest", "sha256": "a" * 64}
        def read_all(binding, cap, materialize=True):
            return json.dumps(value).encode() if binding == manifest else read(binding, cap, materialize)
        case = object.__new__(_Case)
        case.test, case.root = self, Path("/owned")
        case.work = {name: case.root / name for name in ("native", "installed", "stage")}
        case.bindings, case.products, case.phases = copy.deepcopy(current), {}, []
        copies = {str(case.work["native"] / "Main.hs"): value["files"]["native_source"]["sha256"],
                  str(case.work["installed"] / "Main.hs"): value["files"]["installed_source"]["sha256"],
                  str(case.work["installed"] / "Main.jar"): value["files"]["original"]["sha256"],
                  str(case.work["stage"] / "export.json"): value["files"]["export"]["sha256"]}
        with mock.patch(__name__ + "._read_carry", side_effect=read_all), \
                mock.patch.object(Path, "exists", return_value=False), mock.patch.object(Path, "is_symlink", return_value=False), \
                mock.patch.object(shutil, "copy2") as copying, mock.patch(__name__ + "._owned_file"), \
                mock.patch(__name__ + "._hash_file", side_effect=lambda p: copies[str(p)]), \
                mock.patch(__name__ + "._binding", side_effect=lambda p: {"path": str(p), "sha256": copies[str(p)]}), \
                mock.patch.object(case, "tool") as child, mock.patch.object(case, "plan_export", return_value=demo.HELLO_OUT) as continuation:
            self.assertEqual(case.carried(manifest), demo.HELLO_OUT)
            self.assertEqual(case.completed_plan, proof["files"]["plan"])
            self.assertEqual(case.bindings["completed-plan-receipt"], value["native_plan"])
            self.assertEqual({k.removeprefix("completed-plan/") for k in case.bindings if k.startswith("completed-plan/")}, set(proof["files"]))
            self.assertEqual(copying.call_count, 4)
            continuation.assert_called_once_with(demo.HELLO_OUT)
            child.assert_not_called()
            copying.reset_mock()
            continuation.reset_mock()
            proof["files"]["plan"]["sha256"] = "b" * 64
            payloads[value["native_plan"]["path"]] = json.dumps(proof).encode()
            case.bindings = copy.deepcopy(current)
            with self.assertRaises(ValueError):
                case.carried(manifest)
            copying.assert_not_called()
            continuation.assert_not_called()
            child.assert_not_called()

    def test_prepared_manifest_requires_explicit_digest_and_distinct_mode(self):
        self.assertIsNone(_prepared_settings({}))
        good = {PREPARED_ENV: "/owned/prepared.json", PREPARED_SHA_ENV: "a" * 64}
        self.assertEqual(_prepared_settings(good), {"path": "/owned/prepared.json", "sha256": "a" * 64})
        for bad in ({PREPARED_ENV: good[PREPARED_ENV]}, {PREPARED_SHA_ENV: "a" * 64},
                    {**good, PREPARED_ENV: "relative"}, {**good, PREPARED_SHA_ENV: "A" * 64}):
            with self.subTest(bad=bad), mock.patch.object(common, "_run_compiler") as child, self.assertRaises(ValueError):
                _prepared_settings(bad)
            child.assert_not_called()
        self.assertEqual(_source_evidence("carried"), {"input_mode": "carried", "source_count": 0,
            "native_observations": 0, "carried_source_count": 1, "carried_native_observations": 1})
        self.assertEqual(_source_evidence("fresh")["source_count"], 1)
        with self.assertRaises(ValueError):
            _source_evidence("incomplete-pass")

    def test_prepared_prefix_positive_and_dependency_source_record_refusals(self):
        value, current, payloads, read = self.prepared_sample()
        self.assertEqual(_verify_prepared(value, current, read), demo.HELLO_OUT)
        mutations = [lambda v: v["phases"].pop("export"),
                     lambda v: v["files"].pop("native_program"),
                     lambda v: v.update(version=True),
                     lambda v: v.update(native_run_profile="imagined-hash"),
                     lambda v: v["files"]["native_source"].update(sha256="b" * 64),
                     lambda v: v["files"]["producer_test"].update(sha256="b" * 64),
                     lambda v: v["files"]["profile"].update(sha256="b" * 64)]
        for mutate in mutations:
            bad = copy.deepcopy(value)
            mutate(bad)
            with self.subTest(mutation=mutate), mock.patch.object(common, "_run_compiler") as child, self.assertRaises(ValueError):
                _verify_prepared(bad, current, read)
            child.assert_not_called()
        for name in ("cli", "helper", "ghc", "java", "oracle", "sandbox", "classpath-0", "fixture"):
            bad = copy.deepcopy(current)
            bad[name]["sha256"] = "b" * 64
            with self.subTest(dependency=name), self.assertRaises(ValueError):
                _verify_prepared(value, bad, read)
        for phase, role, change in (
                ("native-run", "stdout", lambda raw: b"Jello JVM!\n"),
                ("installed-compile", "command", lambda raw: raw.replace(b"returncode: 0", b"returncode: 1")),
                ("export", "command", lambda raw: raw.replace(b"--validated-sha256", b"--wrong-sha")),
                ("export", "stdout", lambda raw: b"unexpected export output"),
                ("original-validate", "stdout", lambda raw: raw.replace(b'"validated": true', b'"validated": 1')),
                ("original-validate", "stdout", lambda raw: raw.replace(b"installed/Main.jar", b"installed/Fake.jar"))):
            path = value["phases"][phase][role]["path"]
            changed = {path: change(payloads[path])}
            if role == "stdout":
                record = value["phases"][phase]["command"]["path"]
                changed[record] = payloads[record].replace(f"stdout_bytes: {len(payloads[path])}".encode(),
                                                         f"stdout_bytes: {len(changed[path])}".encode())
            with mock.patch.dict(payloads, changed), self.subTest(phase=phase), self.assertRaises(ValueError):
                _verify_prepared(value, current, read)

    def test_prepared_disk_reader_refuses_changed_jar_export_and_unsafe_files(self):
        path = Path("/bound/artifact")
        raw = b"bound bytes"
        binding = {"path": str(path), "sha256": hashlib.sha256(raw).hexdigest()}
        with mock.patch.object(Path, "is_symlink", return_value=False), \
                mock.patch.object(Path, "resolve", return_value=path), \
                mock.patch.object(Path, "is_file", return_value=True), \
                mock.patch.object(Path, "stat", return_value=SimpleNamespace(st_size=len(raw))):
            with mock.patch.object(Path, "open", side_effect=lambda *args: io.BytesIO(raw)):
                self.assertEqual(_read_carry(binding, len(raw)), raw)
                self.assertIsNone(_read_carry(binding, len(raw), False))
                with self.assertRaises(ValueError):
                    _read_carry(binding, len(raw) - 1)
            for label in ("original JAR", "export transport", "source", "native output"):
                with self.subTest(changed=label), mock.patch.object(Path, "open", return_value=io.BytesIO(b"changed")), self.assertRaises(ValueError):
                    _read_carry(binding, 64)
            with mock.patch.object(Path, "is_symlink", return_value=True), self.assertRaises(ValueError):
                _read_carry(binding, 64)
            with mock.patch.object(Path, "resolve", return_value=Path("/elsewhere")), self.assertRaises(ValueError):
                _read_carry(binding, 64)
            with mock.patch.object(Path, "open", return_value=io.BytesIO(raw + b"growth")), self.assertRaises(ValueError):
                _read_carry(binding, len(raw))

    def test_prepared_carried_prefix_enters_same_plan_continuation_without_compiling(self):
        value, current, payloads, read = self.prepared_sample()
        manifest = {"path": "/bound/manifest.json", "sha256": "a" * 64}
        def read_all(binding, cap, materialize=True):
            return json.dumps(value).encode() if binding == manifest else read(binding, cap, materialize)
        case = object.__new__(_Case)
        case.test, case.root, case.log = self, Path("/owned"), Path("/log")
        case.work = {name: Path("/owned") / name for name in ("native", "installed", "stage")}
        case.bindings, case.products, case.phases = copy.deepcopy(current), {}, []
        copies = {str(case.work["native"] / "Main.hs"): value["files"]["native_source"]["sha256"],
                  str(case.work["installed"] / "Main.hs"): value["files"]["installed_source"]["sha256"],
                  str(case.work["installed"] / "Main.jar"): value["files"]["original"]["sha256"],
                  str(case.work["stage"] / "export.json"): value["files"]["export"]["sha256"]}
        with mock.patch(__name__ + "._read_carry", side_effect=read_all), \
                mock.patch.object(Path, "exists", return_value=False), mock.patch.object(Path, "is_symlink", return_value=False), \
                mock.patch.object(shutil, "copy2") as copying, mock.patch(__name__ + "._owned_file"), \
                mock.patch(__name__ + "._hash_file", side_effect=lambda p: copies[str(p)]), \
                mock.patch(__name__ + "._binding", side_effect=lambda p: {"path": str(p), "sha256": copies[str(p)]}), \
                mock.patch.object(case, "tool") as child, mock.patch.object(case, "plan_export", return_value=demo.HELLO_OUT) as continuation:
            self.assertEqual(case.carried(manifest), demo.HELLO_OUT)
        self.assertEqual(copying.call_count, 4)
        continuation.assert_called_once_with(demo.HELLO_OUT)
        child.assert_not_called()
        self.assertEqual(case.phases[0]["original_case"], "incomplete")
        self.assertEqual(case.phases[0]["historical_native_run_profile"], "not-retained")

    def test_typed_envelopes_and_independent_count_boundaries(self):
        export, plan = _samples()
        for kind, value in (("export", export), ("plan", plan)):
            self.assertEqual(_transport(_encode(value), kind, "a" * 64), value)
            for bad in (True, "1", 0, 2):
                mutant = copy.deepcopy(value)
                mutant["version"] = bad
                with self.assertRaises(ValueError):
                    _transport(_encode(mutant), kind, "a" * 64)
        for count in ("0", str((1 << 64) - 1)):
            plan["counts"]["modules"] = count
            _transport(_encode(plan), "plan", "a" * 64)
        for count in (True, 1, "01", "-1", "1.0", "", "١", str(1 << 64)):
            plan["counts"]["modules"] = count
            with self.assertRaises(ValueError):
                _transport(_encode(plan), "plan", "a" * 64)

    def test_schema_bool_inner_strings_and_exact_sha(self):
        export, _ = _samples()
        _entry_bool(export)
        with self.assertRaises(ValueError):
            _transport(_encode(export), "export", "a" * 64)
        export, _ = _samples()
        export["links"][0]["metadata"] = json.loads(export["links"][0]["metadata"])
        with self.assertRaises(ValueError):
            _transport(_encode(export), "export", "a" * 64)
        export, _ = _samples()
        with self.assertRaises(ValueError):
            _transport(_encode(export), "export", "b" * 64)

    def test_canonical_utf8_duplicate_keys_and_byte_caps(self):
        export, _ = _samples()
        for raw in (b" " + _encode(export), _encode(export).replace(b'"version":1', b'"version":1,"version":1'), b"\xff"):
            with self.assertRaises(ValueError):
                _transport(raw, "export", "a" * 64)
        export["links"][0]["metadata"] = oracle._canonical({"unicode": "雪😀"})
        raw = _encode(export)
        with mock.patch.dict(globals(), FILE_CAP=len(raw) - 1), self.assertRaises(ValueError):
            _transport(raw, "export", "a" * 64)
        with mock.patch.dict(globals(), DOC_CAP=len(export["links"][0]["metadata"].encode()) - 1), self.assertRaises(ValueError):
            _transport(raw, "export", "a" * 64)
        total = len(export["entry"].encode()) + len(export["links"][0]["metadata"].encode())
        with mock.patch.dict(globals(), DECODED_CAP=total - 1), self.assertRaises(ValueError):
            _transport(raw, "export", "a" * 64)

    def test_missing_admission_and_malformed_tools_fail_before_child(self):
        good = {"GHC_JVM_NATIVE_PLAN_LEASED": "1", "GHC_JVM_DEMO_CMD": "/install/bin/compiler",
                common.PROFILE_ENV: "/owned/compiler.sb", HELPER_ENV: "/build/native-helper",
                CP_ENV: '["/build/compiler.jar","/install/rts.jar"]'}
        self.assertEqual(_settings(good)[-1], (Path("/build/compiler.jar"), Path("/install/rts.jar")))
        for name in good:
            bad = dict(good)
            bad.pop(name)
            with mock.patch.object(common, "_run_compiler") as child, self.assertRaises(ValueError):
                _settings(bad)
            child.assert_not_called()
        for cp in ('[]', '{}', '[{}]', '[true]', '["relative"]', '["/x","/x"]', '["/x:evil"]'):
            with self.subTest(cp=cp), self.assertRaises(ValueError):
                _settings({**good, CP_ENV: cp})

    def test_tool_boundary_is_same_single_sandbox_with_real_capture_contract(self):
        case = object.__new__(_Case)
        case.test, case.log, case.profile = self, Path("/log"), Path("/profile")
        case.work, case.env, case.phases = {"stage": Path("/work")}, {}, []
        result = SimpleNamespace(returncode=0, stdout=b"", stderr=b"")
        with mock.patch.object(common, "_run_compiler", return_value=result) as run:
            case.tool("apply", ["/java", "apply"])
        run.assert_called_once_with(self, Path("/log"), "apply", ["/java", "apply"], Path("/work"), 120, {}, Path("/profile"))
        self.assertEqual(case.phases[0]["state"], "returned")
        for result in (SimpleNamespace(returncode=1, stdout=b"", stderr=b"refused"),
                       SimpleNamespace(returncode=0, stdout=b"noise", stderr=b""),
                       SimpleNamespace(returncode=0, stdout=b"", stderr=b"warning")):
            with self.assertRaises(AssertionError):
                _success(result)
        # Signals/load failures cannot satisfy a semantic Linker refusal.
        for status in (-24, -15, 1, 2, 5, 125):
            failed = SimpleNamespace(returncode=status, stdout=b"", stderr=b"failure")
            with mock.patch.object(common, "_run_compiler", return_value=failed), self.assertRaises(AssertionError):
                case.tool("root-drop-postvalidate", ["/java", "validate"], expected=3)

    def test_attestation_binds_actual_path_sha_and_true_type(self):
        result = SimpleNamespace(returncode=0, stderr=b"", stdout=b"")
        for doc, valid in (({"validated": True, "jar": "/work/a.jar", "sha256": "a" * 64}, True),
                           ({"validated": 1, "jar": "/work/a.jar", "sha256": "a" * 64}, False),
                           ({"validated": True, "jar": "/other.jar", "sha256": "a" * 64}, False),
                           ({"validated": True, "jar": "/work/a.jar", "sha256": "b" * 64}, False)):
            result.stdout = json.dumps(doc).encode()
            with mock.patch(__name__ + "._hash_file", return_value="a" * 64):
                if valid:
                    self.assertEqual(_attestation(result, Path("/work/a.jar")), "a" * 64)
                else:
                    with self.assertRaises(AssertionError):
                        _attestation(result, Path("/work/a.jar"))

    def test_root_drop_is_structural_not_semantic_evidence(self):
        _, plan = _samples()
        dropped = _root_drop(plan)
        self.assertEqual(dropped["counts"]["kept_bindings"], "0")
        self.assertEqual(json.loads(dropped["links"][0]["metadata"])["static_defs"], ["opaque", {"unkeyable": True}])
        _transport(_encode(dropped), "plan", "a" * 64)

    def test_postvalidation_is_real_phase_and_never_attests_refusal(self):
        case = object.__new__(_Case)
        case.jvm = ["/java", "-cp", "/rts.jar"]
        case.root = Path("/owned")
        jar = Path("/owned/root-drop.jar")
        with mock.patch.object(case, "tool", return_value=object()) as tool, \
                mock.patch(__name__ + "._owned_file", return_value=jar), \
                mock.patch(__name__ + "._attestation") as attest:
            self.assertIsNone(case.validate("root-drop-postvalidate", jar, success=False))
            tool.assert_called_once_with("root-drop-postvalidate", [*case.jvm, "ghcjvm.rts.PrePruneValidate",
                                          "--jar", str(jar)], expected=3, quiet=False)
            attest.assert_not_called()
        with mock.patch.object(case, "tool", return_value="complete capture") as tool, \
                mock.patch(__name__ + "._owned_file", return_value=jar), \
                mock.patch(__name__ + "._attestation", return_value="a" * 64) as attest:
            self.assertEqual(case.validate("staged-validate", jar), "a" * 64)
            tool.assert_called_once_with("staged-validate", [*case.jvm, "ghcjvm.rts.PrePruneValidate",
                                          "--jar", str(jar)], expected=0, quiet=False)
            attest.assert_called_once_with("complete capture", jar)

    def test_owned_output_refuses_symlink_escape_and_nonfile(self):
        path, root = Path("/owned/work/output"), Path("/owned/work")
        with mock.patch.object(Path, "is_symlink", return_value=False), \
                mock.patch.object(Path, "is_file", return_value=True), \
                mock.patch.object(Path, "resolve", return_value=path):
            self.assertEqual(_owned_file(path, root), path)
            with self.assertRaises(ValueError):
                _owned_file(path, Path("/another-root"))
            with mock.patch.object(Path, "is_symlink", return_value=True), self.assertRaises(ValueError):
                _owned_file(path, root)
            with mock.patch.object(Path, "is_file", return_value=False), self.assertRaises(ValueError):
                _owned_file(path, root)
            with mock.patch.object(Path, "resolve", return_value=Path("/outside/secret")), self.assertRaises(ValueError):
                _owned_file(path, root)

    def test_final_binding_drift_fails_after_retaining_phase_evidence(self):
        case = object.__new__(_Case)
        case.test, case.root, case.log = self, Path("/owned/work"), Path("/log")
        case.products, case.phases = {"source": Path("/owned/work/Main.hs")}, [{"state": "returned"}]
        case.bindings = {"original": {"path": "/owned/work/Main.jar", "sha256": "a" * 64}}
        with mock.patch.object(Path, "exists", return_value=True), \
                mock.patch(__name__ + "._owned_file"), mock.patch.object(demo, "retain_build") as retain, \
                mock.patch.object(Path, "write_text") as write, \
                mock.patch(__name__ + "._binding", return_value={"path": "/owned/work/Main.jar", "sha256": "b" * 64}), \
                self.assertRaises(AssertionError):
            case.finalize()
        retain.assert_called_once_with(Path("/log"), "source", Path("/owned/work/Main.hs"))
        self.assertEqual(write.call_count, 2)

    def test_archive_parity_detects_opaque_and_layout_changes(self):
        def jar(rows, comment=b"archive"):
            stream = io.BytesIO()
            with zipfile.ZipFile(stream, "w") as out:
                out.comment = comment
                for name, payload in rows:
                    out.writestr(name, payload)
            stream.seek(0)
            return stream
        original = [(ENTRY, b"entry"), ("M.link.json", b"old"), ("NATIVE/data", b"opaque"), ("LICENSE", b"license")]
        after = [(ENTRY, b"entry"), ("M.link.json", b"new"), ("NATIVE/data", b"opaque"), ("LICENSE", b"license")]
        self.assertEqual(_parity(jar(original), jar(after), jar(after))["link_documents"], 1)
        for rows in (after[::-1], after[:-1], [*after[:2], ("NATIVE/data", b"changed"), after[3]]):
            with self.assertRaises(AssertionError):
                _parity(jar(original), jar(rows), jar(after))
        with self.assertRaises(AssertionError):
            _parity(jar(original), jar(after, b"changed"), jar(after))


class PruneRouteContract(unittest.TestCase):
    """Focused --prune route wiring (static; no toolchain, runs anywhere).

    The strong no-Python witness explicitly scopes metadata pruning OUT
    (its policy record says "outside this test", and a --prune argv is a
    *refused* launcher variant in its pure controls, not a covered path).
    This leg pins the --prune route to its own lane instead: the native
    install surface provides the metadata planner plus digest and the
    module envelope plus producer seeds (Makefile read-only; no Python
    asset, ordering, or 'experimental' wording pinned), and this lane's
    own transport outcome scope disclaims installed prune completion.
    Execution of the planner/helper legs stays UNRUN here (owed to the
    admitted heavy window owned by Root); a skip there is NOT acceptance.
    """

    def test_prune_route_wiring_is_native_and_outside_witness(self) -> None:
        make = (ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertIn("install-native-command:", make,
                      "native install target missing")
        native_span = make[make.index("install-native-command:"):]
        for needle in ("metadata-planner", "metadata-planner.sha256",
                       "module-envelope", "envelope-producer-seeds.txt"):
            self.assertIn(needle, native_span,
                          f"native install surface lacks {needle}")
        witness = (ROOT / "tests/e2e/test_native_no_python_pipeline.py").read_text(
            encoding="utf-8")
        self.assertIn('"metadata_pruning"', witness)
        self.assertIn("outside this test", witness)
        self.assertIn('"--prune"', witness,
                      "--prune argv must stay a refused launcher variant in the witness")
        transport = Path(__file__).read_text(encoding="utf-8")
        self.assertIn("not installed prune completion", transport,
                      "transport lane must keep disclaiming installed prune completion")


if __name__ == "__main__":
    unittest.main()
