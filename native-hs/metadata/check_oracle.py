#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Check graph fixtures with the protected Python implementation, read-only.

This focused test does not compile or launch anything. --observed-stdout,
--observed-stderr and --observed-exit compare an externally sandboxed native
checker's complete capture. --print-inputs prints its ordered fixture argv.
ZIP construction below is only the Python oracle's test-input adapter; the
native helper/checker has no ZIP dependency or production archive behavior.
"""
from __future__ import annotations

import argparse
import hashlib
import importlib.util
import io
import json
from pathlib import Path
import zipfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
FIXTURES = HERE / "fixtures"


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--print-inputs", action="store_true")
    parser.add_argument("--observed-stdout", type=Path)
    parser.add_argument("--observed-stderr", type=Path)
    parser.add_argument("--observed-exit", type=int)
    args = parser.parse_args()
    captured = (args.observed_stdout, args.observed_stderr, args.observed_exit)
    if any(value is not None for value in captured) and any(value is None for value in captured):
        parser.error("supply stdout, stderr and exit together")

    index = json.loads((FIXTURES / "cases.json").read_text(encoding="utf-8"))
    source = ROOT / index["oracle"]["path"]
    assert hashlib.sha256(source.read_bytes()).hexdigest() == index["oracle"]["sha256"], \
        "protected Python oracle changed"
    spec = importlib.util.spec_from_file_location("protected_metadata_pruner", source)
    assert spec is not None and spec.loader is not None
    oracle = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(oracle)

    cases = index["cases"]
    assert len({row["file"] for row in cases}) == len(cases), "duplicate fixture"
    inputs = []
    expected = []
    for row in cases:
        path = (FIXTURES / row["file"]).resolve()
        assert path.parent == FIXTURES, "fixture path outside owned directory"
        payload = path.read_bytes()
        assert hashlib.sha256(payload).hexdigest() == row["sha256"], row["file"]
        model = json.loads(payload.decode("utf-8", "strict"))
        assert oracle._canonical(model).encode("utf-8") == payload, row["file"]
        snapshot = io.BytesIO()
        with zipfile.ZipFile(snapshot, "w", compression=zipfile.ZIP_STORED) as archive:
            archive.writestr(oracle.ENTRY_PATH, oracle._canonical(model["entry"]).encode("utf-8"))
            for number, link in enumerate(model["links"]):
                archive.writestr(f"fixture/{number}.link.json", oracle._canonical(link).encode("utf-8"))
        try:
            (_, _, manifests, bindings, root, _, constructors, entry, _) = \
                oracle._read_program(snapshot.getvalue())
            roots = oracle._roots(root, entry, bindings)
            reached = oracle._reachable(roots, manifests, bindings, constructors)
            result = {"status": "ok", "roots": sorted(roots), "reachable": sorted(reached)}
        except oracle.PruneError as error:
            result = {"status": "refused", "error": str(error)}
        check_result(row, result)
        inputs.append(str(path))
        expected.append(result)

    if args.print_inputs:
        print(json.dumps(["--analyze", *inputs]))
        return 0

    if args.observed_stdout is not None:
        assert args.observed_exit == 0, "native checker transport did not complete"
        assert args.observed_stderr.read_bytes() == b"", "native checker stderr is nonempty"
        output = args.observed_stdout.read_bytes()
        lines = output.splitlines(keepends=True)
        assert len(lines) == len(cases), "native result count differs from fixture count"
        for row, reference, line in zip(cases, expected, lines):
            assert line.endswith(b"\n"), row["file"] + ": missing final LF"
            actual = json.loads(line.decode("utf-8", "strict"))
            assert oracle._canonical(actual).encode("utf-8") + b"\n" == line, \
                row["file"] + ": noncanonical native output"
            check_result(row, actual)
            if reference["status"] == "ok":
                assert actual == reference, row["file"] + ": native/Python graph mismatch"
            else:
                assert set(actual) == {"status", "error"}, row["file"]
        print(f"native/Python: {len(cases)}/{len(cases)} graph cases PASS")
    else:
        good = sum(row["status"] == "ok" for row in cases)
        print(f"Python oracle: {len(cases)}/{len(cases)} graph cases PASS "
              f"({good} positive, {len(cases) - good} refusal); native UNRUN")
    return 0


def check_result(row: dict, result: dict) -> None:
    assert result.get("status") == row["status"], row["file"] + ": wrong decision"
    if row["status"] == "ok":
        assert result == {"status": "ok", "roots": row["roots"], "reachable": row["reachable"]}, \
            row["file"] + ": wrong full-identity graph"
    else:
        assert row["error_contains"] in result.get("error", ""), row["file"] + ": wrong refusal"


if __name__ == "__main__":
    raise SystemExit(main())
