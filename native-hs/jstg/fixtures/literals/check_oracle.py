#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Non-writing independent protected-Python V7.2 corpus check.
Other semantic rules remain outside this slice. --native optionally executes
only this slice's checker through the existing bounded sandbox.
"""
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
ACTUAL_SHA = 'ae55452f2c9376f21a24ec166ce9cc10bfc5458bec077ed737473bf4a69e248c'
REFERENCE_SHA = {
    "docs/spec/JSTG-V2.md": "12a21e7920deb8ac007784e755b82560679b92a1c82184c50378e3adb7e2d030",
    'jstg2/validate.py': '2d9e25c7826833dabe9cc07d921200334ae73f6b49c750983c7d79cc693f2a96',
    'jstg2/header.py': '9666d45b29642fd8e19168cacbe28accc45ec0a94274dcc581b0cb32b25ac337',
    'schemas/jstg-v2.schema.json': '28acda00391db9e195c5201fa640b32a423f1b4690c31374768de2cac6cffb11',
}
def replace_first(value, replacement):
    if isinstance(value, dict):
        if value.get('l') in ['number', 'char']:
            value.clear(); value.update(replacement); return True
        for sub in value.values():
            if replace_first(sub, replacement): return True
    elif isinstance(value, list):
        for sub in value:
            if replace_first(sub, replacement): return True
    return False

def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--actual', type=Path, required=True)
    parser.add_argument('--native', type=Path)
    args = parser.parse_args()
    for path, wanted in REFERENCE_SHA.items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == wanted, path
    raw = args.actual.read_bytes()
    assert hashlib.sha256(raw).hexdigest() == ACTUAL_SHA
    assert validate(raw) == [], 'actual baseline'
    actual = json.loads(raw)
    for ty, val, n in [('int64','-9223372036854775808',0),('int64','-9223372036854775809',1),
                       ('word64','18446744073709551615',0),('word64','18446744073709551616',1),
                       ('char','1114111',0),('char','1114112',1)]:
        mutant = copy.deepcopy(actual)
        replacement = dict(l='char',value=val) if ty == 'char' else dict(l='number',type=ty,value=val)
        assert replace_first(mutant, replacement)
        findings = validate(canonical.rendering(mutant).encode())
        assert sum(f.rule == 'V7.2' for f in findings) == n, (ty, val, findings)
        structural = []; _Structure(structural).document(mutant)
        assert not structural, structural
    corpus = Path(__file__).resolve().parent
    provenance = json.loads((corpus / 'sources.json').read_text())
    for name, binding in provenance.items():
        original = (ROOT / binding['source']).read_bytes()
        assert hashlib.sha256(original).hexdigest() == binding['sha256']
        assert (corpus / name).read_bytes() == original, name
    rows = [line.split() for line in (corpus / 'oracle.tsv').read_text().splitlines()]
    assert len(rows) == len({row[0] for row in rows})
    assert {p.name for p in corpus.glob('*.json')} - {'sources.json'} == {r[0] for r in rows}
    totals = dict(pass_=0, fail=0, uncovered=0)
    for name, wanted, count in rows:
        raw = (corpus / name).read_bytes(); value = json.loads(raw); findings = validate(raw)
        n = sum(f.rule == 'V7.2' for f in findings)
        assert n == int(count), (name, findings)
        if wanted == 'uncovered': assert findings, (name, 'malformed fixture admitted')
        else:
            structural = []; _Structure(structural).document(value)
            assert not structural, (name, structural)
            assert not header.top_level(value) + header.header(value), name
            assert (n == 0) == (wanted == 'pass'), (name, findings)
        totals['pass_' if wanted == 'pass' else wanted] += 1
    print(f'PASS protected V7.2 oracle: actual + 6 actual mutants + {len(rows)} vectors {totals}')
    if args.native:
        sys.path.insert(0, str(ROOT / 'scripts'))
        from jvm_sandbox import launch, native_inputs
        binary = args.native.resolve()
        result = launch([str(binary), str(args.actual.resolve()), str(corpus)],
                        readable=[*native_inputs(binary), args.actual.resolve(), corpus],
                        timeout=120, cpu_seconds=60, jdk=None)
        sys.stdout.buffer.write(result.stdout); sys.stderr.buffer.write(result.stderr)
        assert result.status == 0 and result.ended is None
        assert result.fatal_error_report is None

if __name__ == '__main__': main()
