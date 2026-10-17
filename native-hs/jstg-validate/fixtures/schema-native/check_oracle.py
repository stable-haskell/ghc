#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Independent protected WholeSchema comparison; never regenerates expectations.

--native runs the maintained base-only checker under the existing NOFORK
native sandbox, with 120s wall/60s CPU and denied network. Caller must bind
the exact schema before using validateSchema; this is structural coverage,
not canonical-byte/header/semantic admission or compiler qualification.
"""
from __future__ import annotations

import argparse
import copy
import hashlib
import json
from pathlib import Path
import sys

ROOT = Path(__file__).resolve().parents[4]
sys.path.insert(0, str(ROOT))
sys.path.insert(0, str(ROOT / "scripts"))
from jsonschema import Draft202012Validator
from jstg2.validate import schema
from jvm_sandbox import launch, native_inputs

CORPUS = Path(__file__).resolve().parent
SCHEMA = ROOT / "schemas/jstg-v2.schema.json"
SCHEMA_SHA = "28acda00391db9e195c5201fa640b32a423f1b4690c31374768de2cac6cffb11"
VALIDATOR_SHA = "2d9e25c7826833dabe9cc07d921200334ae73f6b49c750983c7d79cc693f2a96"
ACTUAL_SHA = "ae55452f2c9376f21a24ec166ce9cc10bfc5458bec077ed737473bf4a69e248c"
REAL = [
    ("jstg2/fixtures/pos.C4Rec-O0.json", "cfebe25c9f69e380cba2c0b1306654f05bc09ef9b3c1a68d5ed76351c3f3bf61"),
    ("tests/primops/fixtures/touch-O0.jstg.json", "5ad53f5d92f3b3f074bc5581d9e9a2372356a6045097c3d7572cfb5d53850558"),
    ("jvm/compiler/test/ghcjvm/compiler/fixtures/sched-io-startup/SchedIoMain.jstg.json", "ed44ef1c5f311a50fcfbc360296c5ea31b0f5a7c720456cd28110b81c07b1a44"),
]


def bound(path, digest):
    data = path.read_bytes()
    assert hashlib.sha256(data).hexdigest() == digest, f"binding mismatch: {path}"
    return json.loads(data)


def nodes(value, pointer=""):
    yield pointer, value
    for key in ("properties", "$defs"):
        for name, child in value.get(key, {}).items():
            yield from nodes(child, (pointer + "/" if pointer else "") + key + "/" + name)
    for key in ("items", "not", "if", "then", "else"):
        if key in value:
            yield from nodes(value[key], (pointer + "/" if pointer else "") + key)
    for key in ("oneOf", "allOf"):
        for index, child in enumerate(value.get(key, [])):
            yield from nodes(child, (pointer + "/" if pointer else "") + key + "/" + str(index))


def project(source, pointer):
    if pointer == "-":
        return source
    node = source
    for key in pointer.split("/"):
        node = node[int(key)] if isinstance(node, list) else node[key]
    return {"$defs": source["$defs"], "allOf": [node]}


def bad_namespace(value):
    if isinstance(value, dict):
        return {k: "invalid" if k == "ns" else bad_namespace(v) for k, v in value.items()}
    if isinstance(value, list):
        return [bad_namespace(v) for v in value]
    return value


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--actual", type=Path, required=True)
    parser.add_argument("--native", type=Path)
    args = parser.parse_args()
    source = bound(SCHEMA, SCHEMA_SHA)
    assert hashlib.sha256((ROOT / "jstg2/validate.py").read_bytes()).hexdigest() == VALIDATOR_SHA
    Draft202012Validator.check_schema(source)
    whole = schema().full
    actual = bound(args.actual, ACTUAL_SHA)
    real = [bound(ROOT / name, digest) for name, digest in REAL]
    for name, value in zip(["actual", "C4", "touch", "IO"], [actual, *real]):
        assert whole.is_valid(value), name
        print(f"ORACLE real {name}: pass", flush=True)
    assert not whole.is_valid(bad_namespace(actual)), "actual nested mutant must fail"
    # Validate exact mathematical equality independently from byte canonicality.
    numeric = copy.deepcopy(actual)
    numeric["profile"]["word_bits"] = 64.0
    assert whole.is_valid(numeric)
    corpus_rows = (CORPUS / "oracle.tsv").read_text().splitlines()
    counts = {"pass": 0, "fail": 0}
    pointers = set()
    assert {p.name for p in CORPUS.glob("*.json")} == {r.split()[0] for r in corpus_rows} | {"coverage.json"}
    for row in corpus_rows:
        name, pointer, want, count = row.split()
        value = json.loads((CORPUS / name).read_bytes())
        errors = list(Draft202012Validator(project(source, pointer)).iter_errors(value))
        assert len(errors) == int(count) and (not errors) == (want == "pass"), (name, errors)
        counts[want] += 1
        if name.startswith("node-"):
            pointers.add(pointer if pointer != "-" else "")
    coverage = json.loads((CORPUS / "coverage.json").read_bytes())
    current = {pointer or "/": {"keywords": sorted(node), "witness": True} for pointer, node in nodes(source)}
    assert coverage == current
    assert pointers == {pointer for pointer, _ in nodes(source)}, "every schema node needs an independent witness"
    print(f"PASS projected corpus: {len(corpus_rows)} ({counts}); all {len(coverage)} schema nodes witnessed", flush=True)
    original_rows = (CORPUS / "existing.tsv").read_text().splitlines()
    original_counts = {"pass": 0, "fail": 0}
    for row in original_rows:
        name, want, count, digest = row.split()
        value = bound(ROOT / name, digest)
        errors = list(whole.iter_errors(value))
        assert len(errors) == int(count) and (not errors) == (want == "pass"), (name, errors)
        original_counts[want] += 1
    print(f"PASS protected WholeSchema: {len(original_rows)} existing fixtures {original_counts}; 4 real documents + actual nested mutant", flush=True)
    if args.native:
        binary = args.native.resolve()
        paths = [ROOT / name for name, _ in REAL]
        originals = [ROOT / row.split()[0] for row in original_rows]
        result = launch([str(binary), str(SCHEMA), str(args.actual.resolve()), *map(str, paths), str(CORPUS), str(ROOT)],
                        readable=[*native_inputs(binary), SCHEMA, args.actual.resolve(), *paths, CORPUS, *originals],
                        timeout=120, cpu_seconds=60, jdk=None)
        sys.stdout.buffer.write(result.stdout)
        sys.stdout.flush()
        sys.stderr.buffer.write(result.stderr)
        assert result.status == 0 and result.ended is None, (result.status, result.ended)
        assert result.fatal_error_report is None, "fatal helper report"
        assert not result.stderr, "native checker stderr is not empty"


if __name__ == "__main__":
    main()
