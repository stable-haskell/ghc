#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Independent protected header-function oracle, not full validate().

The API starts after JSON/V1.3 admission. top_level runs first; owned
profile/interface findings dominate the later schema prerequisite for
header()'s arrays of strings. A full composer must keep _Structure before
header(); this slice does not replace that barrier or inspect program bodies.
"""
from collections import Counter
import argparse
import hashlib
import json
from pathlib import Path
import sys
ROOT = Path(__file__).resolve().parents[4]
sys.path.insert(0, str(ROOT))
from jstg2 import header
ACTUAL_SHA = 'ae55452f2c9376f21a24ec166ce9cc10bfc5458bec077ed737473bf4a69e248c'
REFERENCE_SHA = {
    "docs/spec/JSTG-V2.md": "12a21e7920deb8ac007784e755b82560679b92a1c82184c50378e3adb7e2d030",
    'jstg2/header.py': '9666d45b29642fd8e19168cacbe28accc45ec0a94274dcc581b0cb32b25ac337',
    'jstg2/validate.py': '2d9e25c7826833dabe9cc07d921200334ae73f6b49c750983c7d79cc693f2a96',
}
class DuplicateKeys(ValueError): pass

def unique_pairs(pairs):
    result = {}
    for key, value in pairs:
        if key in result: raise DuplicateKeys(key)
        result[key] = value
    return result

def classify(raw):
    # Python dict cannot represent JVal's duplicate keys. They violate the
    # preceding canonical/JSON prerequisite, not a new header finding.
    try: doc = json.loads(raw, object_pairs_hook=unique_pairs)
    except DuplicateKeys: return 'uncovered', '-'
    if not isinstance(doc, dict): return 'uncovered', '-'
    findings = header.top_level(doc)
    if not findings:
        findings = header.profile(doc) + header.interface(doc)
    if not findings:
        if not all(isinstance(doc[k], list) and all(type(v) is str for v in doc[k]) for k in ['opt_flags','requires']):
            return 'uncovered', '-'
        findings = header.header(doc)
    counts = Counter(f.rule for f in findings)
    text = ','.join(f'{rule}={n}' for rule,n in sorted(counts.items())) or '-'
    return ('fail' if findings else 'pass'), text

def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('--actual', type=Path, required=True)
    p.add_argument('--native', type=Path)
    args = p.parse_args()
    for path, sha in REFERENCE_SHA.items():
        assert hashlib.sha256((ROOT/path).read_bytes()).hexdigest() == sha, path
    raw = args.actual.read_bytes()
    assert hashlib.sha256(raw).hexdigest() == ACTUAL_SHA
    assert classify(raw) == ('pass','-'), 'actual baseline'
    corpus = Path(__file__).resolve().parent
    sources = json.loads((corpus/'sources.json').read_text())
    for name, binding in sources.items():
        raw = (ROOT/binding['source']).read_bytes()
        assert hashlib.sha256(raw).hexdigest() == binding['sha256']
        assert (corpus/name).read_bytes() == raw, name
    rows = [line.split() for line in (corpus/'oracle.tsv').read_text().splitlines()]
    assert len(rows) == len({r[0] for r in rows})
    assert {p.name for p in corpus.glob('*.json')} - {'sources.json'} == {r[0] for r in rows}
    totals = Counter()
    for name, want, rules in rows:
        result = classify((corpus/name).read_bytes())
        assert result == (want,rules), (name,result,(want,rules))
        totals[want] += 1
    print(f'PASS protected header functions: actual + {len(rows)} vectors {dict(totals)}')
    if args.native:
        sys.path.insert(0,str(ROOT/'scripts'))
        from jvm_sandbox import launch, native_inputs
        binary = args.native.resolve()
        r = launch([str(binary),str(args.actual.resolve()),str(corpus)],
                   readable=[*native_inputs(binary),args.actual.resolve(),corpus],timeout=120,cpu_seconds=60,jdk=None)
        sys.stdout.buffer.write(r.stdout);sys.stderr.buffer.write(r.stderr)
        assert r.status == 0 and r.ended is None and r.fatal_error_report is None
if __name__ == '__main__': main()
