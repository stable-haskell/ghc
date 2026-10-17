#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Check committed V4.1 vectors against the unchanged Python validator.

Run from the repository root with --actual PATH; optionally pass --native
PATH to run ScopeValidateCheck on the SAME actual document and corpus.
The independent counts in oracle.tsv are checked, never rewritten here.
Other semantic findings are outside this slice. Uncovered vectors violate
the schema/header prerequisite and must have an actual oracle finding.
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


def local_ord_mutant(value):
    """Change only ww variable USE ordinals; leave every binder untouched."""
    if isinstance(value, list):
        return [local_ord_mutant(v) for v in value]
    if isinstance(value, dict):
        result = {k: local_ord_mutant(v) for k, v in value.items()}
        ident = result.get("var")
        if isinstance(ident, dict) and "unit" not in ident and ident.get("name") == "ww":
            ident["ord"] = 99
        return result
    return value


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--actual", type=Path, required=True)
    parser.add_argument("--native", type=Path)
    args = parser.parse_args()
    raw = args.actual.read_bytes()
    assert hashlib.sha256(raw).hexdigest() == ACTUAL_SHA256, "actual document binding mismatch"
    assert hashlib.sha256((ROOT / "jstg2/validate.py").read_bytes()).hexdigest() == VALIDATOR_SHA256
    assert validate(raw) == [], "actual protected-oracle baseline failed"
    actual = json.loads(raw)
    mutants = {"actual-local-ord": local_ord_mutant(actual)}
    missing = copy.deepcopy(actual)
    missing["externals"] = missing["externals"][1:]
    mutants["actual-missing-external"] = missing
    for name, value in mutants.items():
        findings = validate(rendering(value).encode())
        count = sum(f.rule == "V4.1" for f in findings)
        assert count > 0, (name, findings)
        print(f"ORACLE {name}: V4.1={count}", flush=True)
    corpus = Path(__file__).resolve().parent
    rows = (corpus / "oracle.tsv").read_text().splitlines()
    assert {p.name for p in corpus.glob("*.json")} == {r.split()[0] for r in rows}
    for row in rows:
        name, want, count_text = row.split()
        findings = validate((corpus / name).read_bytes())
        count = sum(f.rule == "V4.1" for f in findings)
        assert count == int(count_text), (name, findings)
        if want == "fail":
            assert count > 0, (name, findings)
        elif want == "pass":
            assert count == 0, (name, findings)
        if want == "uncovered":
            assert findings, (name, "malformed vector unexpectedly admitted")
        else:
            structural = []
            _Structure(structural).document(json.loads((corpus / name).read_bytes()))
            assert not structural, (name, structural)
        print(f"ORACLE {name}: scope={want} V4.1={count}", flush=True)
    print(f"PASS protected oracle: actual + 2 actual mutants + {len(rows)} vectors", flush=True)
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
