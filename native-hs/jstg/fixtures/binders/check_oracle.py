#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Recheck V3 fixture counts with the unchanged independent Python oracle.

Requires --actual PATH. Optional --native BINARY also executes the actual
document, actual mutants and corpus through the maintained NOFORK native
sandbox (network denied, fixed environment, 120s wall/60s CPU).
oracle.tsv records actual protected-validator counts; this probe NEVER
rewrites it. Other semantic rules are deliberately outside this slice.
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
from jvm_sandbox import launch, native_inputs
from jstg2.canonical import rendering
from jstg2.validate import _Structure, validate

ACTUAL_SHA256 = "ae55452f2c9376f21a24ec166ce9cc10bfc5458bec077ed737473bf4a69e248c"
VALIDATOR_SHA256 = "2d9e25c7826833dabe9cc07d921200334ae73f6b49c750983c7d79cc693f2a96"
RULES = ("V3.2", "V3.3", "V3.4")


def id_mutant(value, local):
    if isinstance(value, list):
        return [id_mutant(v, local) for v in value]
    if isinstance(value, dict):
        result = {k: id_mutant(v, local) for k, v in value.items()}
        ident = result.get("id")
        if isinstance(ident, dict):
            if local and "unit" not in ident and ident.get("name") == "ww":
                ident["ord"] = 99
            elif not local and "unit" in ident and ident.get("name") == "$trModule4":
                ident["ord"] = 1
        return result
    return value


def counts(findings):
    return [sum(f.rule == rule for f in findings) for rule in RULES]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--actual", type=Path, required=True)
    parser.add_argument("--native", type=Path)
    args = parser.parse_args()
    raw = args.actual.read_bytes()
    assert hashlib.sha256(raw).hexdigest() == ACTUAL_SHA256, "actual input binding mismatch"
    assert hashlib.sha256((ROOT / "jstg2/validate.py").read_bytes()).hexdigest() == VALIDATOR_SHA256
    assert validate(raw) == [], "protected-oracle actual baseline failed"
    actual = json.loads(raw)
    duplicate = copy.deepcopy(actual)
    duplicate["bindings"].append(copy.deepcopy(duplicate["bindings"][0]))
    foreign = copy.deepcopy(actual)
    foreign["module"]["name"] = "Other"
    probes = [("actual-local-binder-ord", id_mutant(actual, True), "V3.4"),
              ("actual-internal-top-ord", id_mutant(actual, False), "V3.3"),
              ("actual-duplicate-top", duplicate, "V3.2"),
              ("actual-wrong-module", foreign, "V3.2")]
    for name, value, rule in probes:
        result = counts(validate(rendering(value).encode()))
        assert result[RULES.index(rule)] > 0, (name, result)
        print(f"ORACLE {name}: V3.2/V3.3/V3.4={result}", flush=True)
    corpus = Path(__file__).resolve().parent
    rows = (corpus / "oracle.tsv").read_text().splitlines()
    assert {p.name for p in corpus.glob("*.json")} == {r.split()[0] for r in rows}
    for row in rows:
        name, want, *recorded = row.split()
        data = (corpus / name).read_bytes()
        findings = validate(data)
        result = counts(findings)
        assert result == list(map(int, recorded)), (name, findings)
        if want == "uncovered":
            assert findings, (name, "malformed vector unexpectedly admitted")
        else:
            structural = []
            _Structure(structural).document(json.loads(data))
            assert not structural, (name, structural)
            expected = next(("fail-" + rule for rule, n in zip(RULES, result) if n), "pass")
            assert want == expected, (name, want, result)
        print(f"ORACLE {name}: {want} counts={result}", flush=True)
    print(f"PASS protected oracle: actual + 4 actual mutants + {len(rows)} vectors", flush=True)
    if args.native:
        binary = args.native.resolve()
        result = launch([str(binary), str(args.actual.resolve()), str(corpus)],
                        readable=[*native_inputs(binary), args.actual.resolve(), corpus],
                        timeout=120, cpu_seconds=60, jdk=None)
        sys.stdout.buffer.write(result.stdout)
        sys.stdout.flush()
        sys.stderr.buffer.write(result.stderr)
        sys.stderr.flush()
        assert result.status == 0 and result.ended is None, (result.status, result.ended)
        assert result.fatal_error_report is None, "fatal helper report"


if __name__ == "__main__":
    main()
