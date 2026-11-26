#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Protected V1.1 raw-byte oracle versus the bounded native String checker.

Invalid UTF-8 byte cases are checked by the protected byte oracle only and
explicitly excluded from native String acceptance. No expectation is rewritten.
Optional --native uses the maintained network/fork-denying native sandbox.
"""
from __future__ import annotations

import argparse
import hashlib
from pathlib import Path
import sys

ROOT = Path(__file__).resolve().parents[4]
sys.path.insert(0, str(ROOT))
sys.path.insert(0, str(ROOT / "scripts"))
from jstg2 import canonical
from jvm_sandbox import launch, native_inputs

CORPUS = Path(__file__).resolve().parent
ORACLE_SHA = "9721cde84dfc74187e789bab2de1fe3778f1018b8a34fe74eee5f61445322974"
SPEC_SHA = "12a21e7920deb8ac007784e755b82560679b92a1c82184c50378e3adb7e2d030"
ACTUAL_SHA = "ae55452f2c9376f21a24ec166ce9cc10bfc5458bec077ed737473bf4a69e248c"
REAL = [
    ("jstg2/fixtures/pos.C4Rec-O0.json", "cfebe25c9f69e380cba2c0b1306654f05bc09ef9b3c1a68d5ed76351c3f3bf61"),
    ("tests/primops/fixtures/touch-O0.jstg.json", "5ad53f5d92f3b3f074bc5581d9e9a2372356a6045097c3d7572cfb5d53850558"),
    ("jvm/compiler/test/ghcjvm/compiler/fixtures/sched-io-startup/SchedIoMain.jstg.json", "ed44ef1c5f311a50fcfbc360296c5ea31b0f5a7c720456cd28110b81c07b1a44"),
]


def bound(path, digest):
    data = path.read_bytes()
    assert hashlib.sha256(data).hexdigest() == digest, f"binding mismatch: {path}"
    return data


def oracle(data):
    try:
        canonical.parse(data)
        return "pass"
    except canonical.CanonicalError:
        return "fail"


def check_rows(base, rows):
    counts = {"pass": 0, "fail": 0, "uncovered": 0, "byte-only": 0}
    for row in rows:
        name, want, protected, digest = row.split()
        data = bound(base / name, digest)
        assert oracle(data) == protected, (name, "protected byte oracle disagrees")
        if want == "byte-only":
            try:
                data.decode("utf-8")
            except UnicodeDecodeError:
                pass
            else:
                raise AssertionError((name, "byte-only fixture decodes strictly"))
            assert protected == "fail"
        else:
            data.decode("utf-8")  # strict, no replacement and no BOM stripping
            if want != "uncovered":
                assert want == protected, name
        counts[want] += 1
    return counts


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--actual", type=Path, required=True)
    parser.add_argument("--native", type=Path)
    args = parser.parse_args()
    bound(ROOT / "jstg2/canonical.py", ORACLE_SHA)
    bound(ROOT / "docs/spec/JSTG-V2.md", SPEC_SHA)
    actual = bound(args.actual, ACTUAL_SHA)
    real = [bound(ROOT / name, digest) for name, digest in REAL]
    for name, data in zip(["actual", "C4", "touch", "IO"], [actual, *real]):
        assert oracle(data) == "pass", name
    for name, mutant in [("newline", actual + b"\n"), ("BOM", b"\xef\xbb\xbf" + actual), ("space", b" " + actual)]:
        assert oracle(mutant) == "fail", name
    rows = (CORPUS / "oracle.tsv").read_text().splitlines()
    existing = (CORPUS / "existing.tsv").read_text().splitlines()
    assert {p.name for p in CORPUS.glob("*.json")} == {r.split()[0] for r in rows}
    counts = check_rows(CORPUS, rows)
    originals = check_rows(ROOT, existing)
    print(f"PASS protected canonical byte oracle: {len(rows)} vectors {counts}", flush=True)
    print(f"PASS protected canonical byte oracle: {len(existing)} existing fixtures {originals}; 4 real documents + 3 actual mutants", flush=True)
    print("BOUND: byte-only cases do not qualify native UTF-8 decoding; String-only surrogate probes have no valid UTF-8 byte encoding", flush=True)
    if args.native:
        binary = args.native.resolve()
        paths = [ROOT / name for name, _ in REAL]
        inputs = [ROOT / row.split()[0] for row in existing if row.split()[1] != "byte-only"]
        result = launch([str(binary), str(args.actual.resolve()), *map(str, paths), str(CORPUS), str(ROOT)],
                        readable=[*native_inputs(binary), args.actual.resolve(), *paths, CORPUS, *inputs],
                        timeout=120, cpu_seconds=60, jdk=None)
        sys.stdout.buffer.write(result.stdout)
        sys.stdout.flush()
        sys.stderr.buffer.write(result.stderr)
        assert result.status == 0 and result.ended is None, (result.status, result.ended)
        assert result.fatal_error_report is None and not result.stderr


if __name__ == "__main__":
    main()
