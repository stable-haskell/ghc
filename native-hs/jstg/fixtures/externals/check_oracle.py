#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Check V4.3 counts using the unchanged independent Python validator.

Requires --actual PATH and also binds the committed real touch-O0 fixture.
Optional --native BINARY uses the maintained NOFORK/native sandbox with
fixed environment, denied network, 120s wall and 60s CPU. oracle.tsv is
checked and never rewritten. This is not full-validator qualification.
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
REAL = ROOT / "tests/primops/fixtures/touch-O0.jstg.json"
REAL_SHA256 = "5ad53f5d92f3b3f074bc5581d9e9a2372356a6045097c3d7572cfb5d53850558"
VALIDATOR_SHA256 = "2d9e25c7826833dabe9cc07d921200334ae73f6b49c750983c7d79cc693f2a96"


def extra(unit, module):
    return {"id": {"entity": "binding", "unit": unit, "module": module,
                   "name": "externalProofUnused", "ns": "v"},
            "arity": 0, "details": "other", "lf": "unknown"}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--actual", type=Path, required=True)
    parser.add_argument("--native", type=Path)
    args = parser.parse_args()
    raw = args.actual.read_bytes()
    assert hashlib.sha256(raw).hexdigest() == ACTUAL_SHA256, "actual document binding mismatch"
    assert hashlib.sha256(REAL.read_bytes()).hexdigest() == REAL_SHA256, "real fixture binding mismatch"
    assert hashlib.sha256((ROOT / "jstg2/validate.py").read_bytes()).hexdigest() == VALIDATOR_SHA256
    assert validate(raw) == [] and validate(REAL.read_bytes()) == [], "real baseline oracle failure"
    actual = json.loads(raw)
    real = json.loads(REAL.read_bytes())
    probes = []
    for name in ("duplicate", "reversed", "unused", "home", "missing"):
        value = copy.deepcopy(actual)
        entries = value["externals"]
        if name == "duplicate":
            entries.insert(1, copy.deepcopy(entries[0]))
        elif name == "reversed":
            entries.reverse()
        elif name == "unused":
            entries.append(extra("external-proof", "ZZZ"))
        elif name == "home":
            entries.append(extra(actual["module"]["unit"], actual["module"]["name"]))
        else:
            del entries[0]
        probes.append(("actual-" + name, value, "pass" if name == "missing" else "fail"))
    unused_real = copy.deepcopy(real)
    unused_real["bindings"] = []
    probes.append(("real-touch-unused-table", unused_real, "fail"))
    for name, value, want in probes:
        findings = validate(rendering(value).encode())
        count = sum(f.rule == "V4.3" for f in findings)
        assert (count > 0) == (want == "fail"), (name, findings)
        if name == "actual-missing":
            assert any(f.rule == "V4.1" for f in findings), "missing entry must still fail V4.1"
        print(f"ORACLE {name}: V4.3={count} expected={want}", flush=True)
    corpus = Path(__file__).resolve().parent
    rows = (corpus / "oracle.tsv").read_text().splitlines()
    assert {p.name for p in corpus.glob("*.json")} == {r.split()[0] for r in rows}
    for row in rows:
        name, want, recorded = row.split()
        data = (corpus / name).read_bytes()
        findings = validate(data)
        count = sum(f.rule == "V4.3" for f in findings)
        assert count == int(recorded), (name, findings)
        if want == "uncovered":
            assert findings, (name, "malformed vector unexpectedly admitted")
        else:
            structural = []
            _Structure(structural).document(json.loads(data))
            assert not structural, (name, structural)
            assert (count > 0) == (want == "fail"), (name, findings)
        print(f"ORACLE {name}: {want} V4.3={count}", flush=True)
    print(f"PASS protected oracle: 2 real documents + 6 mutants + {len(rows)} vectors", flush=True)
    if args.native:
        binary = args.native.resolve()
        result = launch([str(binary), str(args.actual.resolve()), str(REAL), str(corpus)],
                        readable=[*native_inputs(binary), args.actual.resolve(), REAL, corpus],
                        timeout=120, cpu_seconds=60, jdk=None)
        sys.stdout.buffer.write(result.stdout)
        sys.stdout.flush()
        sys.stderr.buffer.write(result.stderr)
        sys.stderr.flush()
        assert result.status == 0 and result.ended is None, (result.status, result.ended)
        assert result.fatal_error_report is None, "fatal helper report"


if __name__ == "__main__":
    main()
