#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Module gate for the W0.5 primop table.

Fail closed when the pinned ``primops.txt.pp`` is absent or hash-mismatched.
When present, regenerates into a temporary directory and requires byte-identical
outputs against ``primops/generated/``. Also checks that the implemented names in
``primops/implemented-names.txt`` map exactly onto table rows with matching
operand/result arity from ``primops/implemented-specs.tsv``, compared under the
STG saturation rule in ``generate_primops.stg_call_arity`` (X10R-1).
"""
from __future__ import annotations

import argparse
import filecmp
import json
import os
import shutil
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))
import generate_primops as gen  # noqa: E402

GENERATED = ROOT / "primops" / "generated"
IMPLEMENTED_SPECS = ROOT / "primops" / "implemented-specs.tsv"

# Artefacts that must regenerate byte-identically.
COMPARE_PATHS = [
    "table.jsonl",
    "table.tsv",
    "table.meta.json",
    "SOURCE_SHA256",
    "doc-rows.md",
    "compiler-stubs/RefusingPrimopTable.java",
    "rts-stubs/RefusingPrimopRts.java",
    "test-skeletons/test_unimplemented_primop_skeletons.py",
]


def die(msg: str, code: int = 1) -> None:
    print(f"check_primops: {msg}", file=sys.stderr)
    raise SystemExit(code)


def load_specs() -> dict[str, tuple[int, int]]:
    if not IMPLEMENTED_SPECS.is_file():
        die(f"missing {IMPLEMENTED_SPECS}")
    out: dict[str, tuple[int, int]] = {}
    for line in IMPLEMENTED_SPECS.read_text(encoding="utf-8").splitlines():
        if not line.strip():
            continue
        name, arity, results = line.split("\t")
        out[name] = (int(arity), int(results))
    if len(out) != gen.IMPLEMENTED_COUNT:
        die(f"expected {gen.IMPLEMENTED_COUNT} implemented specs, found {len(out)}")
    return out


def check_mapping(table_path: Path) -> None:
    specs = load_specs()
    names = gen.load_implemented()
    if names != set(specs):
        die(
            "implemented-names.txt and implemented-specs.tsv disagree: "
            f"only-names={sorted(names - set(specs))[:5]} "
            f"only-specs={sorted(set(specs) - names)[:5]}"
        )
    rows = [json.loads(line) for line in table_path.read_text(encoding="utf-8").splitlines()]
    pin = gen.load_pin()
    if len(rows) != pin["expected_primop_rows"]:
        die(f"table has {len(rows)} rows, expected {pin['expected_primop_rows']}")
    by_name: dict[str, list[dict]] = {}
    for row in rows:
        by_name.setdefault(row["name"], []).append(row)
    missing = sorted(names - set(by_name))
    if missing:
        die(f"implemented names absent from table: {missing[:10]}")
    arity_mismatches: list[str] = []
    for name in sorted(names):
        # Prefer a non-vector row when duplicate external names exist.
        candidates = by_name[name]
        row = next((r for r in candidates if r.get("vector") in ("[]", "", None)), candidates[0])
        # X10R-1: compare Spec to table under the saturation rule, not raw type arity.
        call_ops, call_res = gen.stg_call_arity(row["operand_reps"], row["result_reps"])
        got = (len(call_ops), len(call_res))
        if got != specs[name]:
            type_got = (len(row["operand_reps"]), len(row["result_reps"]))
            arity_mismatches.append(
                f"{name}: table+rule={got} (type={type_got}) "
                f"Primops.java={specs[name]} sig={row['type_sig']}"
            )
        if not row["implemented"]:
            arity_mismatches.append(f"{name}: implemented flag false in table")
    if arity_mismatches:
        die("arity/mapping mismatches:\n  " + "\n  ".join(arity_mismatches[:20]))
    # D5/SG3-12: the committed flags must equal the live-overlay derivation
    # (implemented names routed through overlay_implemented per row), not
    # merely agree as sets with the names file. Single pass builds the
    # committed set, the overlaid set, and the AR-6 vector trap list.
    committed: set[str] = set()
    overlaid: set[str] = set()
    vector_impl: list[dict] = []
    for r in rows:
        if r["implemented"]:
            committed.add(r["name"])
        if gen.overlay_implemented(r["name"], r.get("vector") or "[]", names):
            overlaid.add(r["name"])
        if r["implemented"] and gen.is_vector_row(r.get("vector") or "[]"):
            vector_impl.append(r)
    if committed != overlaid:
        die(
            "committed table flags disagree with the live overlay: "
            f"extra={sorted(committed - overlaid)[:5]} "
            f"missing={sorted(overlaid - committed)[:5]}"
        )
    # AR-6: vector ByteArray rows must never inherit the Array name flag.
    if vector_impl:
        sample = [
            f"{r['internal_name']}/{r['name']}" for r in vector_impl[:5]
        ]
        die(f"vector rows marked implemented (AR-6 trap): {sample}")
    print(
        f"check_primops: {gen.IMPLEMENTED_COUNT} implemented names map exactly "
        "(table+saturation-rule arity/results match Primops.java)"
    )


def check_regen(tmpdir: Path) -> None:
    pin = gen.load_pin()
    source = gen.resolve_source(pin, require=True)
    assert source is not None
    out = tmpdir / "generated"
    gen.generate_into(out, source, pin)
    if not GENERATED.is_dir():
        die(f"missing checked-in generated tree {GENERATED}")
    for rel in COMPARE_PATHS:
        left = out / rel
        right = GENERATED / rel
        if not left.is_file():
            die(f"generator did not produce {rel}")
        if not right.is_file():
            die(f"checked-in artefact missing: {rel}")
        if not filecmp.cmp(left, right, shallow=False):
            die(f"byte mismatch after regeneration: {rel}")
    print(f"check_primops: byte-identical regeneration OK ({len(COMPARE_PATHS)} artefacts)")


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--mapping-only",
        action="store_true",
        help=f"only check the {gen.IMPLEMENTED_COUNT}-name mapping (still requires table.jsonl)",
    )
    args = parser.parse_args(argv)

    # TMPDIR must stay outside the tree under test.
    # Use a path-boundary check: startswith(tree) falsely treats sibling
    # directories like ``jvm-ghc-gates`` as inside ``jvm-ghc`` (GATE attempt 3).
    tree = ROOT.resolve()
    tmp = os.environ.get("TMPDIR", "")
    if tmp:
        try:
            Path(tmp).resolve().relative_to(tree)
        except ValueError:
            pass
        else:
            die(f"TMPDIR={tmp} is inside the worktree; use a path outside the tree")

    check_mapping(GENERATED / "table.jsonl")
    if args.mapping_only:
        return 0

    with tempfile.TemporaryDirectory(prefix="check-primops-") as td:
        check_regen(Path(td))
    print("check_primops: PASS")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
