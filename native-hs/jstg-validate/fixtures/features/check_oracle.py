#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Independent protected-Python V2.5 oracle for the committed feature corpus.

No frontend, compilation or native execution. --actual binds the existing
producer document; --native optionally runs the Haskell checker in the
existing bounded sandbox. Never rewrites fixtures, expectations or oracles.
Other semantic findings do not belong to this V2.5-only slice.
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
from jstg2 import canonical, header
from jstg2.validate import _Structure, validate

ACTUAL_SHA = "ae55452f2c9376f21a24ec166ce9cc10bfc5458bec077ed737473bf4a69e248c"
# Filled from the unchanged protected references before corpus construction.
REFERENCE_SHA = {
    "docs/spec/JSTG-V2.md": "12a21e7920deb8ac007784e755b82560679b92a1c82184c50378e3adb7e2d030",
    "jstg2/validate.py": "2d9e25c7826833dabe9cc07d921200334ae73f6b49c750983c7d79cc693f2a96",
    "jstg2/header.py": "9666d45b29642fd8e19168cacbe28accc45ec0a94274dcc581b0cb32b25ac337",
    "schemas/jstg-v2.schema.json": "28acda00391db9e195c5201fa640b32a423f1b4690c31374768de2cac6cffb11",
}
FEATURES = ["bignat", "ffi", "prim-call", "profiling", "rubbish", "ticks", "vec"]

def count(raw):
    return sum(f.rule == "V2.5" for f in validate(raw))

def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--actual", type=Path, required=True)
    parser.add_argument("--native", type=Path)
    args = parser.parse_args()
    for path, wanted in REFERENCE_SHA.items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == wanted, path
    raw = args.actual.read_bytes()
    assert hashlib.sha256(raw).hexdigest() == ACTUAL_SHA, "actual producer binding"
    assert validate(raw) == [], "actual baseline"
    actual = json.loads(raw)
    for feature in FEATURES:
        mutant = copy.deepcopy(actual)
        if feature in mutant["requires"]:
            mutant["requires"].remove(feature)
        else:
            mutant["requires"] = sorted(mutant["requires"] + [feature])
        assert count(canonical.rendering(mutant).encode()) == 1, feature
    corpus = Path(__file__).resolve().parent
    provenance = json.loads((corpus / "sources.json").read_text())
    for name, binding in provenance.items():
        original = ROOT / binding["source"]
        assert hashlib.sha256(original.read_bytes()).hexdigest() == binding["sha256"]
        assert (corpus / name).read_bytes() == original.read_bytes(), name
        assert json.loads(original.read_bytes())["requires"] == binding["requires"]
    assert sum(bool(v["requires"]) for v in provenance.values()) == 3, "three real nonempty-feature captures"
    rows = [line.split() for line in (corpus / "oracle.tsv").read_text().splitlines()]
    assert len(rows) == len({row[0] for row in rows})
    assert {p.name for p in corpus.glob("*.json")} - {"sources.json"} == {r[0] for r in rows}
    totals = {"pass": 0, "fail": 0, "uncovered": 0}
    for name, wanted, expected_count in rows:
        raw = (corpus / name).read_bytes()
        value = json.loads(raw)
        findings = validate(raw)
        n = sum(f.rule == "V2.5" for f in findings)
        assert n == int(expected_count), (name, findings)
        if wanted == "uncovered":
            assert findings, (name, "malformed vector admitted by protected oracle")
        else:
            structural = []
            _Structure(structural).document(value)
            assert not structural, (name, structural)
            assert not header.top_level(value) + header.header(value), name
            assert (n == 0) == (wanted == "pass"), (name, findings)
        totals[wanted] += 1
    print(f"PASS protected V2.5 oracle: actual + 7 actual mutants + {len(rows)} vectors {totals}")
    if args.native:
        sys.path.insert(0, str(ROOT / "scripts"))
        from jvm_sandbox import launch, native_inputs
        binary = args.native.resolve()
        result = launch([str(binary), str(args.actual.resolve()), str(corpus)],
                        readable=[*native_inputs(binary), args.actual.resolve(), corpus],
                        timeout=120, cpu_seconds=60, jdk=None)
        sys.stdout.buffer.write(result.stdout)
        sys.stderr.buffer.write(result.stderr)
        assert result.status == 0 and result.ended is None, (result.status, result.ended)
        assert result.fatal_error_report is None

if __name__ == "__main__":
    main()
