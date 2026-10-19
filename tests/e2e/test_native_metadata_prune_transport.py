# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Private S1 native metadata planning acceptance; actual execution UNRUN.

Select NativeMetadataPruneTransport.test_round_trip or test_refusals separately
under the existing admitted whole-tree controller. Both start with the original
repository Hello, copied outside the checkout, and a fresh pinned native oracle
BEFORE installed compilation. No builds, cached programs, forced plans or
installed --prune claim. Missing setup FAILS before children; a lease marker is
only a prerequisite, never admission proof. The external controller still owns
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
        (self.log / "inputs.json").write_text(json.dumps({"files": self.bindings,
            "source_count": 1, "source": str(FIXTURE), "qualification": "private S1 only",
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
        self.tool("native-plan", [str(self.helper), "--export", str(self.export), "--out", str(self.plan)])
        self.plan_value = _transport(_bounded(self.plan, FILE_CAP), "plan", self.sha)
        test.assertEqual([r["path"] for r in self.plan_value["links"]], paths)
        self.phases.append({"phase": "transport-digests", "export": _binding(self.export), "plan": _binding(self.plan)})
        self.bindings["export"] = _binding(self.export)
        self.bindings["plan"] = _binding(self.plan)
        return observed.stdout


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
        (case.log / "outcome.json").write_text(json.dumps({"source_count": 1, "native_observations": 1,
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
        (case.log / "outcome.json").write_text(json.dumps({"source_count": 1, "refusal_selector": True,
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


if __name__ == "__main__":
    unittest.main()
