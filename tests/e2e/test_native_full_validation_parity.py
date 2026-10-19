#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Small full-pipeline native/Python differential; no compiler is run here.

Default: pure bindings, protected-oracle, selection and protocol controls.
Actual execution requires ALL selectors below and the integrator's heavy lease:

  GHC_JVM_FULL_VALIDATION_LEASED=1
  GHC_JVM_FULL_VALIDATION_CHECKER=/absolute/built/FullValidationCheck
  GHC_JVM_FULL_VALIDATION_CHECKER_SHA256=<caller-bound binary SHA256>
  GHC_JVM_FULL_VALIDATION_ACTUAL=/absolute/ae554/producer/jstg/Main.jstg.json
  GHC_JVM_FULL_VALIDATION_RESULTDIR=/absolute/new/owned/results
  python3 -B tests/e2e/test_native_full_validation_parity.py -v

The maintained CLI is exactly FullValidationCheck SCHEMA DOC... . The caller
binds its build/toolchain to the recorded source hashes; a binary hash alone
does not prove how it was built. Run this test under the existing outer host,
tree-RSS and process guards. The existing native sandbox supplies deny-default
filesystem access, no network/fork, 120 wall / 60 CPU seconds and 1 MiB/stream.
No installed driver, frontend, byte decoder or resource-admission claim follows.

The explicit corpus is 17 documents: ae554 + three committed real positives,
twelve refusals (including the real IO capture, which Python rejects at V5.1,
and the depth-129/depth-256 array documents rejected by the schema), and one
depth-257 native-uncovered resource input. The deterministic depth-256/257 inputs are
written under the caller's fresh result directory and bound before execution;
repository fixtures and oracles remain read-only. Native Uncovered has its OWN
denominator and is never acceptance or a parity pass. Native stage expectations
check the maintained pipeline's barriers, not equality with Python's different
rule order. No port's bulk unit corpus is repeated.

Inputs MUST decode as strict UTF-8, without replacement or BOM stripping.
FullValidationCheck uses readFile, not BoundedInput: invalid UTF-8 byte cases
are excluded explicitly, and no native byte-transport parity is claimed.
"""
from __future__ import annotations

import hashlib
import importlib.metadata
import io
import json
import os
from pathlib import Path
import re
import shutil
import sys
import tempfile
import time
import unittest
from dataclasses import dataclass
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path[:0] = [str(ROOT), str(ROOT / "scripts")]
from jstg2 import canonical, header, validate as protected  # noqa: E402
from jvm_sandbox import launch, native_inputs, Record  # noqa: E402

PREFIX = "GHC_JVM_FULL_VALIDATION_"
SCHEMA = ROOT / "schemas/jstg-v2.schema.json"
ACTUAL_SHA = "ae55452f2c9376f21a24ec166ce9cc10bfc5458bec077ed737473bf4a69e248c"
MAX_INPUT_BYTES = 4 * 1024 * 1024
OUTPUT_CAP = 1024 * 1024
STAGES = frozenset({"canonical", "parse", "schema", "header", "features",
                    "externals", "metadata", "literals", "tables", "composed"})
COUNT_KEYS = ("acceptance_parity", "refusal_parity", "mismatch",
              "native_uncovered", "transport_failure", "unrun")
NATIVE_MODULES = ("FullValidation", "FullValidationCheck", "CanonicalValidate", "SchemaValidate",
                  "HeaderValidate", "FeatureValidate", "ExternalValidate", "MetadataValidate",
                  "LiteralValidate", "TableValidate", "Composer", "Validate", "BinderValidate",
                  "ScopeValidate", "FreeValidate", "ExprValidate", "CaseValidate", "LetValidate",
                  "TickValidate")
SOURCE_PINS = {
    "schemas/jstg-v2.schema.json": "28acda00391db9e195c5201fa640b32a423f1b4690c31374768de2cac6cffb11",
    "jstg2/validate.py": "2d9e25c7826833dabe9cc07d921200334ae73f6b49c750983c7d79cc693f2a96",
    "jstg2/canonical.py": "9721cde84dfc74187e789bab2de1fe3778f1018b8a34fe74eee5f61445322974",
    "jstg2/header.py": "9666d45b29642fd8e19168cacbe28accc45ec0a94274dcc581b0cb32b25ac337",
    "jstg2/finding.py": "591819d27dbbda7ba79fb578ea35ea6c0ccb946e06e8e9cf62c0c12cb936d0fa",
    "native-hs/jstg-validate/FullValidation.hs": "23b40150294f2ac8b8d5c18fae03ffb124e5bf033e48982d8483c2b4bb312c5e",
    "native-hs/jstg-validate/FullValidationCheck.hs": "4c6d61fc940f62e193209703e31158d6340d4ff56fa73a4204cddd2f0713016f",
}


@dataclass(frozen=True)
class Case:
    name: str
    path: Path
    sha256: str
    rules: tuple[str, ...]
    native_class: str
    stage: str


def fixture(name, relative, digest, rules=(), verdict="pass", stage="-"):
    return Case(name, ROOT / relative, digest, rules, verdict, stage)


# Real capture provenance: jstg2/fixtures/PROVENANCE.json, the unchanged touch
# fixture, and sched-io-startup's adjacent source. Port fixtures retain their
# own README/oracle provenance. These are exact existing bytes, never repairs.
CASES = (
    fixture("C4", "jstg2/fixtures/pos.C4Rec-O0.json",
            "cfebe25c9f69e380cba2c0b1306654f05bc09ef9b3c1a68d5ed76351c3f3bf61"),
    fixture("touch", "tests/primops/fixtures/touch-O0.jstg.json",
            "5ad53f5d92f3b3f074bc5581d9e9a2372356a6045097c3d7572cfb5d53850558"),
    fixture("C3-closure", "jstg2/fixtures/pos.C3Clos-O1.json",
            "094775e4785b82c8039bdef5d84472640b5c4e605030001c8c86524adec58e06"),
    fixture("IO-refusal", "jvm/compiler/test/ghcjvm/compiler/fixtures/sched-io-startup/SchedIoMain.jstg.json",
            "ed44ef1c5f311a50fcfbc360296c5ea31b0f5a7c720456cd28110b81c07b1a44",
            ("V5.1",), "fail", "composed"),
    fixture("canonical-space", "native-hs/jstg-validate/fixtures/canonical-native/neg-whitespace-00.json",
            "19ad4f109270169ad234dd5d2a951fe4c7f3c16b9357c1bd4ccef8525d676f64",
            ("V1.1",), "fail", "canonical"),
    fixture("schema-rep", "jstg2/fixtures/V8.1.neg.unknown-rep.json",
            "804731f9f3956ac1330b131de2331c734781203a6e5faf95b75716e3822440c5",
            ("V8.1",), "fail", "schema"),
    fixture("header-order", "native-hs/jstg-validate/fixtures/header-native/neg-order-opt_flags-138.json",
            "aa6ef3b127e690d3e7f81c08d03722900864c7c191c5a71fdffd59c6ddaa8dff",
            ("V2.3",), "fail", "header"),
    fixture("features", "jstg2/fixtures/V2.5.neg.extra-feature.json",
            "2dc7d13223c362e2208b593c50e59289e8ba2aaa298039129932df078ece0233",
            ("V2.5",), "fail", "features"),
    fixture("externals", "jstg2/fixtures/V4.3.neg.unused-external.json",
            "9f49d45071d3c89e5c12046ec27caa7d83ad7321f1ddc0a1b70d6a79117feaa7",
            ("V4.3",), "fail", "externals"),
    fixture("metadata", "jstg2/fixtures/V6.6.neg.tagtoenum-two-args.json",
            "486b04212be974f43bc666fd9c76a5066335b70e9d5c146ac4a850eb8f994fc1",
            ("V6.6",), "fail", "metadata"),
    fixture("literals", "native-hs/jstg-validate/fixtures/literals/neg-int8-below.json",
            "988ddb1c93fb9b81be3f11ba85fc9869fbb55d937110d1b6f85fda0208905beb",
            ("V7.2",), "fail", "literals"),
    fixture("tables", "jstg2/fixtures/V9.1.neg.used-constructor-missing.json",
            "460ee2c9327cbc00b9217ebe703161245168a918d87395a4f556217fe4e666f0",
            ("V9.1",), "fail", "tables"),
    fixture("composed-scope", "jstg2/fixtures/V4.1.neg.non-recursive-let-self-reference.json",
            "1161584d4250139be294dae422cc703379d0eb14aea69ff3be17315547dbd964",
            ("V4.1",), "fail", "composed"),
    fixture("depth-129-covered", "native-hs/jstg-validate/fixtures/canonical-native/depth-129.json",
            "e1b6a767efda695ed26993a0a7ddd323c19c0cc20f97685ee2a8e203e531f766",
            ("V1.3",), "fail", "schema"),
)


def write_depth_boundary_inputs(directory: Path) -> tuple[Case, ...]:
    """Create exact 256/257 nested-array probes in the owned result directory.

    Python's protected V1.3 finding is unchanged for both top-level arrays.
    Native canonical validation accepts the 256-boundary input, after which
    schema validation refuses the array; depth 257 remains native-uncovered.
    """
    directory.mkdir(parents=True, exist_ok=False)
    cases = []
    for name, depth, native_class, stage in (
        ("depth-256-boundary", 256, "fail", "schema"),
        ("depth-257-boundary", 257, "uncovered", "canonical"),
    ):
        raw = (b"[" * depth) + b"0" + (b"]" * depth)
        path = directory / f"{name}.json"
        path.write_bytes(raw)
        cases.append(Case(name, path, hashlib.sha256(raw).hexdigest(),
                          ("V1.3",), native_class, stage))
    return tuple(cases)


def digest(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def strict_input(path: Path, expected: str) -> bytes:
    # Bound the read itself, not just the post-read length. Native readFile is
    # admitted only after this exact file has passed the byte/UTF-8 prerequisite.
    with path.open("rb") as source:
        raw = source.read(MAX_INPUT_BYTES + 1)
    if len(raw) > MAX_INPUT_BYTES:
        raise ValueError(f"input byte cap: {path}")
    raw.decode("utf-8", errors="strict")
    if hashlib.sha256(raw).hexdigest() != expected:
        raise ValueError(f"input binding mismatch: {path}")
    return raw


def selected(actual: Path | None = None,
             boundary_cases: tuple[Case, ...] = ()) -> tuple[Case, ...]:
    if actual is None:
        return (*CASES, *boundary_cases)
    return (Case("actual-ae554", actual, ACTUAL_SHA, (), "pass", "-"),
            *CASES, *boundary_cases)


def oracle(case: Case) -> list[dict[str, str]]:
    findings = protected.validate(strict_input(case.path, case.sha256))
    rules = tuple(sorted({f.rule for f in findings}))
    if rules != case.rules:
        raise AssertionError(f"protected oracle expectation changed: {case.name}: {rules}")
    return [{"rule": f.rule, "path": f.path, "message": f.message} for f in findings]


def parse_native(raw: bytes, cases: tuple[Case, ...]) -> list[dict[str, str]]:
    text = raw.decode("utf-8", errors="strict")
    lines = text.splitlines(keepends=True)
    if len(lines) != len(cases):
        raise ValueError("native output does not contain exactly one row per input")
    rows = []
    for line, case in zip(lines, cases):
        match = re.fullmatch(r"(pass|fail|uncovered) @([a-z-]+): (.*)\n", line)
        if match is None or match[3] != str(case.path):
            raise ValueError(f"native row/path/order malformed: {case.name}")
        verdict, stage = match[1], match[2]
        if (verdict == "pass" and stage != "-") or (verdict != "pass" and stage not in STAGES):
            raise ValueError(f"native verdict/stage malformed: {case.name}")
        rows.append({"name": case.name, "class": verdict, "stage": stage})
    return rows


def category(case: Case, row: dict[str, str]) -> str:
    if row["class"] == "uncovered":
        return "native_uncovered"
    if row["stage"] != case.stage or (row["class"] == "pass") != (not case.rules):
        return "mismatch"
    return "acceptance_parity" if row["class"] == "pass" else "refusal_parity"


def assess(record: Record, cases: tuple[Case, ...]) -> dict:
    counts = dict.fromkeys(COUNT_KEYS, 0)
    result = {"selected": len(cases), "counts": counts, "rows": []}
    try:
        if record.ended or record.fatal_error_report is not None or record.stderr:
            raise ValueError("native execution ended, reported a fatal error, or wrote stderr")
        rows = parse_native(record.stdout, cases)
        expected_rc = 0 if all(row["class"] == "pass" for row in rows) else 1
        if record.status != expected_rc:
            raise ValueError(f"native CLI exit {record.status}; rows imply {expected_rc}")
    except (ValueError, UnicodeError) as exc:
        counts["transport_failure"] = len(cases)
        result["error"] = str(exc)
        return result  # Partial rows are never acceptance.
    for case, row in zip(cases, rows):
        row["category"] = category(case, row)
        row["expected_class"] = case.native_class
        row["expected_stage"] = case.stage
        row["expected_native_refusal"] = (row["class"], row["stage"]) == (case.native_class, case.stage)
        counts[row["category"]] += 1
    result["rows"] = rows
    return result


def settings(env) -> tuple[Path, str, Path, Path]:
    if env.get(PREFIX + "LEASED") != "1":
        raise unittest.SkipTest("SKIP (NOT ACCEPTANCE): explicit full-validation heavy lease absent; 15 UNRUN")
    values = []
    for key in ("CHECKER", "CHECKER_SHA256", "ACTUAL", "RESULTDIR"):
        value = env.get(PREFIX + key)
        if not value:
            raise unittest.SkipTest(f"SKIP (NOT ACCEPTANCE): {PREFIX + key} absent; 15 UNRUN")
        values.append(value)
    checker, expected, actual, resultdir = values
    if re.fullmatch("[0-9a-f]{64}", expected) is None:
        raise ValueError("checker SHA256 must be an exact lowercase digest")
    paths = [Path(checker), Path(actual), Path(resultdir)]
    if any(not p.is_absolute() or any(c in str(p) for c in "\n\r") for p in paths):
        raise ValueError("selectors must be absolute single-line paths")
    binary, actual_path, results = [p.resolve() for p in paths]
    if not binary.is_file() or not os.access(binary, os.X_OK) or digest(binary) != expected:
        raise ValueError("bound native checker is unavailable or has different bytes")
    if results == ROOT or ROOT in results.parents or results.exists():
        raise ValueError("RESULTDIR must be a new owned path outside the checkout")
    strict_input(actual_path, ACTUAL_SHA)
    return binary, expected, actual_path, results


def bindings(cases, binary, expected):
    paths = {ROOT / relative for relative in SOURCE_PINS}
    paths.update(ROOT / "native-hs/jstg-validate" / (name + ".hs") for name in NATIVE_MODULES)
    paths.add(ROOT / "native-hs/jstg-reader/Jstg/Json.hs")
    paths.update({ROOT / "scripts/jvm_sandbox.py", Path(__file__).resolve(), binary})
    paths.update(case.path for case in cases)
    for relative, pin in SOURCE_PINS.items():
        if digest(ROOT / relative) != pin:
            raise ValueError(f"protected/source binding mismatch: {relative}")
    for case in cases:
        strict_input(case.path, case.sha256)
    if digest(binary) != expected:
        raise ValueError("checker changed since selector admission")
    return {str(path): digest(path) for path in sorted(paths)}


def write_json(path, value):
    path.write_text(json.dumps(value, sort_keys=True, indent=2) + "\n", encoding="utf-8")


def exercise(binary, expected, actual, results):
    results.mkdir(parents=True, exist_ok=False)
    boundary_cases = write_depth_boundary_inputs(results / "generated-boundaries")
    cases = selected(actual, boundary_cases)
    before = bindings(cases, binary, expected)
    protected_rows = {case.name: oracle(case) for case in cases}
    write_json(results / "bindings-before.json", before)
    write_json(results / "python-findings.json", protected_rows)
    argv = [str(binary), str(SCHEMA), *(str(case.path) for case in cases)]
    metadata = {"argv": argv, "checker_sha256": expected,
                "bounds": {"wall_seconds": 120, "cpu_seconds": 60, "stream_bytes": OUTPUT_CAP},
                "strict_utf8_only": True,
                "python": sys.version, "python_executable_sha256": digest(Path(sys.executable).resolve()),
                "python_dependencies": {p: importlib.metadata.version(p) for p in
                    ("jsonschema", "jsonschema-specifications", "referencing", "rpds-py", "attrs")}}
    workdirs = []

    def started(proc, work):
        workdirs.append(work.parent)
        metadata["child"] = {"pid": proc.pid, "pgid": os.getpgid(proc.pid),
                             "started_monotonic": time.monotonic(), "sandbox_dir": str(work.parent)}
        (results / "profile.sb").write_bytes((work.parent / "profile.sb").read_bytes())
        write_json(results / "execution.json", metadata)

    started_at = time.monotonic()
    try:
        inputs = native_inputs(binary)  # Existing linked-library discovery, not a compiler invocation.
        otool = shutil.which("otool")
        metadata["otool"] = None if otool is None else {"path": otool, "sha256": digest(Path(otool).resolve())}
        metadata["readable"] = [str(p) for p in inputs]
        record = launch(argv, readable=[*inputs, SCHEMA, *(c.path for c in cases)],
                        timeout=120, cpu_seconds=60, cap=OUTPUT_CAP, jdk=None, started=started)
        (results / "native.stdout").write_bytes(record.stdout)
        (results / "native.stderr").write_bytes(record.stderr)
        outcome = assess(record, cases)
        metadata.update({"returncode": record.status, "ended": record.ended,
                         "fatal_error_report": record.fatal_error_report})
    except Exception as exc:
        # Preserve execution/discovery failures distinctly from semantic verdicts.
        counts = dict.fromkeys(COUNT_KEYS, 0)
        counts["transport_failure"] = len(cases)
        outcome = {"selected": len(cases), "counts": counts,
                   "error": f"{type(exc).__name__}: {exc}", "rows": []}
    finally:
        metadata["wall_seconds"] = time.monotonic() - started_at
        metadata["sandbox_dirs_removed"] = bool(workdirs) and all(not p.exists() for p in workdirs)
        write_json(results / "execution.json", metadata)
    try:
        after = bindings(cases, binary, expected)
        write_json(results / "bindings-after.json", after)
        outcome["bindings_stable"] = before == after
    except (OSError, ValueError, UnicodeError) as exc:
        outcome["bindings_stable"] = False
        outcome["binding_error"] = f"{type(exc).__name__}: {exc}"
    outcome["sandbox_dirs_removed"] = metadata["sandbox_dirs_removed"]
    write_json(results / "outcome.json", outcome)
    return outcome


class PureControls(unittest.TestCase):
    def test_fixture_selection_and_denominators(self):
        self.assertEqual(len(CASES), 14)
        with tempfile.TemporaryDirectory(prefix="full-validation-depth-controls-") as tmp:
            boundaries = write_depth_boundary_inputs(Path(tmp) / "inputs")
            cases = selected(Path("/bound/producer/Main.jstg.json"), boundaries)
        self.assertEqual(len(cases), 17)
        self.assertEqual(len({c.name for c in cases}), 17)
        self.assertEqual([sum(c.native_class == v for c in cases) for v in ("pass", "fail", "uncovered")], [4, 12, 1])
        self.assertEqual({c.stage for c in cases if c.native_class == "fail"}, STAGES - {"parse"})
        self.assertEqual([(c.name, c.native_class, c.stage) for c in cases[-2:]],
                         [("depth-256-boundary", "fail", "schema"),
                          ("depth-257-boundary", "uncovered", "canonical")])
        self.assertTrue(all(c.rules == ("V1.3",) for c in cases[-2:]))
        depth129 = next(c for c in cases if c.name == "depth-129-covered")
        self.assertEqual((depth129.rules, depth129.native_class, depth129.stage),
                         (("V1.3",), "fail", "schema"))

    def test_protected_sources_and_schema_bound(self):
        for relative, expected in SOURCE_PINS.items():
            with self.subTest(path=relative):
                self.assertEqual(digest(ROOT / relative), expected)

    def test_existing_strict_utf8_fixture_oracle(self):
        for case in CASES:
            with self.subTest(case=case.name):
                findings = oracle(case)
                self.assertEqual(bool(findings), bool(case.rules))

    def test_io_capture_is_a_refusal_not_positive(self):
        case = next(c for c in CASES if c.name == "IO-refusal")
        self.assertEqual(case.rules, ("V5.1",))
        self.assertEqual(case.native_class, "fail")

    def test_stage_discriminators_meet_earlier_shape_prerequisites(self):
        for case in CASES:
            if case.stage == "canonical":
                continue
            with self.subTest(case=case.name):
                doc = canonical.parse(strict_input(case.path, case.sha256))
                self.assertEqual(protected.schema().full.is_valid(doc), case.stage != "schema")
                if case.stage not in {"schema", "header"}:
                    self.assertEqual(header.top_level(doc) + header.profile(doc)
                                     + header.interface(doc) + header.header(doc), [])

    def test_invalid_utf8_transport_excluded(self):
        path = ROOT / "native-hs/jstg-validate/fixtures/canonical-native/byte-only-invalid-utf8-0.json"
        with self.assertRaises(UnicodeDecodeError):
            strict_input(path, digest(path))

    def test_byte_cap_before_decode_or_native_execution(self):
        with mock.patch(__name__ + ".MAX_INPUT_BYTES", 16), \
                mock.patch.object(Path, "open", return_value=io.BytesIO(b"\xff" * 17)):
            with self.assertRaisesRegex(ValueError, "input byte cap"):
                strict_input(Path("/not-read"), "0" * 64)

    def test_parser_exact_protocol(self):
        case = CASES[0]
        self.assertEqual(parse_native(f"pass @-: {case.path}\n".encode(), (case,))[0]["class"], "pass")
        for raw in (b"", f"pass @schema: {case.path}\n".encode(),
                    b"pass @-: /different\n", f"pass @-: {case.path}".encode(),
                    f"pass @-: {case.path}\nextra\n".encode(), b"\xff"):
            with self.subTest(raw=raw), self.assertRaises((ValueError, UnicodeError)):
                parse_native(raw, (case,))

    def test_same_admission_wrong_stage_is_mismatch(self):
        case = next(c for c in CASES if c.name == "features")
        self.assertEqual(category(case, {"class": "fail", "stage": "header"}), "mismatch")

    def test_uncovered_never_counts_as_parity(self):
        for case in CASES:
            self.assertEqual(category(case, {"class": "uncovered", "stage": "canonical"}), "native_uncovered")

    def test_false_admission_and_false_refusal_are_mismatches(self):
        self.assertEqual(category(CASES[0], {"class": "fail", "stage": "schema"}), "mismatch")
        self.assertEqual(category(CASES[3], {"class": "pass", "stage": "-"}), "mismatch")

    def test_transport_failure_never_uses_partial_rows(self):
        raw = f"pass @-: {CASES[0].path}\n".encode()
        for record in (Record(0, raw, b"", None, None), Record(1, raw, b"oops", None, None),
                       Record(1, raw, b"", "timeout", None), Record(-9, raw, b"", None, None)):
            result = assess(record, CASES)
            self.assertEqual(result["counts"]["transport_failure"], 14)
            self.assertEqual(result["counts"]["acceptance_parity"], 0)

    def test_recorded_rows_have_disjoint_denominators(self):
        # Fabricated protocol controls only; these rows are NOT native evidence.
        with tempfile.TemporaryDirectory(prefix="full-validation-depth-controls-") as tmp:
            cases = selected(boundary_cases=write_depth_boundary_inputs(Path(tmp) / "inputs"))
        raw = "".join(f"{c.native_class} @{c.stage}: {c.path}\n" for c in cases).encode()
        result = assess(Record(1, raw, b"", None, None), cases)
        self.assertEqual(result["counts"], dict(acceptance_parity=3, refusal_parity=12,
                         mismatch=0, native_uncovered=1, transport_failure=0, unrun=0))
        self.assertEqual(sum(result["counts"].values()), result["selected"])
        self.assertEqual(assess(Record(0, raw, b"", None, None), cases)["counts"]["transport_failure"], 16)

    def test_missing_selectors_skip_without_execution(self):
        env = {PREFIX + "LEASED": "1"}
        with mock.patch(__name__ + ".launch") as run:
            with self.assertRaisesRegex(unittest.SkipTest, "NOT ACCEPTANCE"):
                settings({})
            for key in ("CHECKER", "CHECKER_SHA256", "ACTUAL", "RESULTDIR"):
                with self.assertRaisesRegex(unittest.SkipTest, key):
                    settings(env)
                env[PREFIX + key] = "/present" if key != "CHECKER_SHA256" else "0" * 64
            run.assert_not_called()

    def test_checker_binding_failure_is_error_not_skip(self):
        env = {PREFIX + "LEASED": "1", PREFIX + "CHECKER": "/bound/checker",
               PREFIX + "CHECKER_SHA256": "0" * 64, PREFIX + "ACTUAL": "/bound/doc",
               PREFIX + "RESULTDIR": "/owned/new-results"}
        with mock.patch.object(Path, "is_file", return_value=True), \
                mock.patch(__name__ + ".os.access", return_value=True), \
                mock.patch(__name__ + ".digest", return_value="1" * 64), \
                mock.patch(__name__ + ".launch") as run:
            with self.assertRaisesRegex(ValueError, "different bytes"):
                settings(env)
            run.assert_not_called()

    def test_execution_error_and_changed_bindings_preserve_outcome(self):
        # Pure fake-launch control: no native program, otool or resource probe.
        with tempfile.TemporaryDirectory(prefix="full-validation-parity-control-") as tmp, \
                mock.patch(__name__ + ".bindings", side_effect=[{}, ValueError("changed")]), \
                mock.patch(__name__ + ".oracle", return_value=[]), \
                mock.patch(__name__ + ".native_inputs", return_value=[]), \
                mock.patch(__name__ + ".shutil.which", return_value=None), \
                mock.patch(__name__ + ".launch", side_effect=OSError("not launched")) as run:
            results = Path(tmp) / "results"
            result = exercise(Path(__file__), "0" * 64, Path("/not-read"), results)
            self.assertEqual(result["counts"]["transport_failure"], 17)
            self.assertEqual(sum(result["counts"].values()), 17)
            self.assertFalse(result["bindings_stable"])
            self.assertIn("changed", result["binding_error"])
            self.assertIn("not launched", result["error"])
            self.assertEqual(json.loads((results / "outcome.json").read_bytes()), result)
            self.assertEqual(run.call_args.kwargs["timeout"], 120)
            self.assertEqual(run.call_args.kwargs["cpu_seconds"], 60)
            self.assertEqual(run.call_args.kwargs["cap"], OUTPUT_CAP)
            self.assertNotIn("sandbox", run.call_args.kwargs)  # existing default stays enabled


class NativeParity(unittest.TestCase):
    def test_bound_checker(self):
        try:
            config = settings(os.environ)
        except unittest.SkipTest as exc:
            print(exc, flush=True)
            raise
        result = exercise(*config)
        print("FULL VALIDATION " + json.dumps(result["counts"], sort_keys=True), flush=True)
        self.assertEqual(result["selected"], 17)
        self.assertTrue(result["bindings_stable"], result)
        self.assertTrue(result["sandbox_dirs_removed"], result)
        self.assertEqual(result["counts"], dict(acceptance_parity=4, refusal_parity=12,
                         mismatch=0, native_uncovered=1, transport_failure=0, unrun=0), result)
        self.assertTrue(all(row["expected_native_refusal"] for row in result["rows"]), result)
        # The single expected uncovered input is not a validated document.
        self.assertEqual([r["name"] for r in result["rows"] if r["class"] == "uncovered"],
                         ["depth-257-boundary"])


if __name__ == "__main__":
    unittest.main()
