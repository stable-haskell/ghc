#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Focused plan differential: invoke unchanged Python pruning, never reimplement it.

No compiler/native program is launched. --print-inputs emits the ordered native
checker argv; observed captures must come from the existing owned native guard.
Synthetic ZIP IO exists ONLY in this Python test adapter. Neither Haskell plan
module parses/writes ZIPs or changes production pruning/full-export behavior.
"""
from __future__ import annotations

import argparse
import copy
import hashlib
import importlib.util
import io
import json
from pathlib import Path
import tempfile
import zipfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
FIXTURES = HERE / "fixtures"
PLAN_FIXTURES = FIXTURES / "prune-plan"
COUNT_KEYS = ("modules", "original_bindings", "kept_bindings",
              "original_static_defs", "kept_static_defs")


def reference_plan(oracle, model: dict) -> dict:
    snapshot = io.BytesIO()
    names = [f"fixture/{i}.link.json" for i in range(len(model["links"]))]
    with zipfile.ZipFile(snapshot, "w", compression=zipfile.ZIP_STORED) as archive:
        archive.writestr(oracle.ENTRY_PATH, oracle._canonical(model["entry"]).encode("utf-8"))
        for name, link in zip(names, model["links"]):
            archive.writestr(name, oracle._canonical(link).encode("utf-8"))
        archive.writestr("fixture/payload.class", b"unchanged-test-payload")
    raw = snapshot.getvalue()
    try:
        (_, _, manifests, bindings, root, _, constructors, entry, _) = oracle._read_program(raw)
        roots = oracle._roots(root, entry, bindings)
        reached = oracle._reachable(roots, manifests, bindings, constructors)
        with tempfile.TemporaryDirectory(prefix="metadata-plan-oracle-") as owned:
            source, destination = Path(owned) / "original.jar", Path(owned) / "pruned.jar"
            source.write_bytes(raw)
            counts = oracle.prune_program_jar(
                source, destination, validated_sha256=hashlib.sha256(raw).hexdigest())
            with zipfile.ZipFile(destination) as archive:
                assert archive.read("fixture/payload.class") == b"unchanged-test-payload"
                links = [json.loads(archive.read(name).decode("utf-8", "strict")) for name in names]
        return {"status": "ok", "counts": {key: counts[key] for key in COUNT_KEYS},
                "links": links, "roots": sorted(roots), "reachable": sorted(reached)}
    except oracle.PruneError as error:
        return {"status": "refused", "error": str(error)}


def check_result(row: dict, actual: dict, reference: dict) -> None:
    assert actual.get("status") == row["status"], row["file"] + ": wrong decision"
    if row["status"] == "ok":
        assert actual == reference, row["file"] + ": complete metadata/count/graph mismatch"
        if "expected_counts" in row:
            assert actual["counts"] == row["expected_counts"], row["file"] + ": wrong counts"
    else:
        assert set(actual) == {"status", "error"}, row["file"]
        assert row["error_contains"] in actual.get("error", ""), row["file"] + ": wrong refusal"


def comparator_probes(cases: list[dict], expected: list[dict]) -> int:
    """Reject meaningful synthetic wrong outputs; never stand in for Haskell."""
    by_name = {row["file"]: (row, result) for row, result in zip(cases, expected)}
    row, reference = by_name["all-other-fields-and-row-order.json"]
    mutants = []
    value = copy.deepcopy(reference)
    value["counts"]["kept_bindings"] = 0
    mutants.append((row, value, reference))
    value = copy.deepcopy(reference)
    value["links"].reverse()
    mutants.append((row, value, reference))
    value = copy.deepcopy(reference)
    value["links"][0]["bindings"].reverse()
    mutants.append((row, value, reference))
    for field in ("constructors", "imports", "statics", "class", "opaque_extra"):
        value = copy.deepcopy(reference)
        del value["links"][0][field]
        mutants.append((row, value, reference))
    for removed in (0, 1):  # earlier reached duplicate and opaque numeric row
        value = copy.deepcopy(reference)
        del value["links"][0]["static_defs"][removed]
        mutants.append((row, value, reference))
    value = copy.deepcopy(reference)
    value["roots"] = []
    mutants.append((row, value, reference))
    row_b, reference_b = by_name["same-snapshot-reach-b.json"]
    _, reference_a = by_name["same-snapshot-reach-a.json"]
    mutants.append((row_b, reference_a, reference_b))
    refused = next((r, e) for r, e in zip(cases, expected) if r["status"] == "refused")
    mutants.append((refused[0], {"status": "refused", "error": "unrelated reason"}, refused[1]))
    for case, actual, good in mutants:
        try:
            check_result(case, actual, good)
        except AssertionError:
            continue
        raise AssertionError(case["file"] + ": comparator admitted synthetic wrong output")
    return len(mutants)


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
    index = json.loads((PLAN_FIXTURES / "cases.json").read_text(encoding="utf-8"))
    source = ROOT / index["oracle"]["path"]
    assert hashlib.sha256(source.read_bytes()).hexdigest() == index["oracle"]["sha256"], \
        "protected Python oracle changed"
    spec = importlib.util.spec_from_file_location("protected_plan_pruner", source)
    assert spec is not None and spec.loader is not None
    oracle = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(oracle)
    cases = index["cases"]
    inputs, expected = [], []
    assert len({row["file"] for row in cases}) == len(cases), "duplicate fixture"
    for row in cases:
        path = (PLAN_FIXTURES / row["file"]).resolve()
        assert path.is_relative_to(FIXTURES), "fixture path outside owned corpus"
        payload = path.read_bytes()
        assert hashlib.sha256(payload).hexdigest() == row["sha256"], row["file"]
        model = json.loads(payload.decode("utf-8", "strict"))
        assert oracle._canonical(model).encode("utf-8") == payload, row["file"]
        result = reference_plan(oracle, model)
        check_result(row, result, result)
        inputs.append(str(path))
        expected.append(result)
    probes = comparator_probes(cases, expected)
    if args.print_inputs:
        print(json.dumps(["--analyze", *inputs]))
        return 0
    if args.observed_stdout is not None:
        assert args.observed_exit == 0, "native checker transport did not complete"
        assert args.observed_stderr.read_bytes() == b"", "native checker stderr is nonempty"
        lines = args.observed_stdout.read_bytes().splitlines(keepends=True)
        assert len(lines) == len(cases), "native result count differs from fixture count"
        for row, reference, line in zip(cases, expected, lines):
            assert line.endswith(b"\n"), row["file"] + ": missing final LF"
            actual = json.loads(line.decode("utf-8", "strict"))
            assert oracle._canonical(actual).encode("utf-8") + b"\n" == line, \
                row["file"] + ": noncanonical native output"
            check_result(row, actual, reference)
        print(f"native/Python: {len(cases)}/{len(cases)} metadata plans PASS")
    else:
        print(f"Python oracle: {len(cases)}/{len(cases)} metadata plans PASS "
              f"({index['original_cases']} unchanged graph fixtures, {index['new_cases']} new); "
              f"{probes} synthetic wrong-output probes rejected; native UNRUN")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
