# SPDX-License-Identifier: Apache-2.0
"""Deterministic ~1 MiB JSTG-shaped JSON fixture generator (family json-parse-render).

Builds a structural JSON document from a deterministic Haskell-shaped value
generator, then pads with trailing JSON whitespace to exactly 1,048,576
bytes. The fixture contains ASCII strings, explicit escape cases, duplicate
object keys (preserved, never canonicalized), numbers with retained text,
and a fixed-width seed-bearing field ("seed_value":"0000000000") that the
kernel rewrites per iteration at constant width.
"""
from __future__ import annotations

import argparse
import json
from pathlib import Path

TARGET_BYTES = 1048576
SEED_FIELD_WIDTH = 10


def escape_case(i: int) -> str:
    cases = [
        "quote\"here",
        "back\\slash",
        "new\nline",
        "tab\there",
        "cr\rhere",
        "unicode\u00e9clair",
        "slash/twig",
    ]
    return cases[i % len(cases)]


def build_structure(records: int, seed: int) -> list:
    out = []
    for i in range(records):
        v = (seed * 6364136223846793005 + i * 1442695040888963407) % (2**64)
        out.append(
            {
                "id": i,
                "seed_value": "0" * SEED_FIELD_WIDTH,
                "name": f"mod_{i}_{escape_case(i)}",
                "name_dup": f"first_{i}",
                "value": v,
                "ratio": f"{i}.125e+{(i % 7) - 3}",
                "flags": [i % 2 == 0, i % 3 == 0, None],
                "nested": {"a": [1, 2, {"b": f"x{i}"}], "c": {"d": [True, False]}},
            }
        )
    # Duplicate keys are preserved by construction below (raw text splice).
    return out


def render_compact(doc: list) -> str:
    return json.dumps(doc, separators=(",", ":"), ensure_ascii=True)


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description="Generate frozen JSON fixture")
    parser.add_argument("--seed", type=int, default=0)
    parser.add_argument("--out", type=Path, required=True)
    args = parser.parse_args(argv)

    records = 500
    while True:
        body = render_compact(build_structure(records, args.seed))
        # Splice a duplicate key into the first record to prove the parser
        # and renderer preserve duplicates instead of canonicalizing them.
        dup = body.replace('"name_dup":', '"name_dup":"shadow","name_dup":', 1)
        head = '{"fixture":' + dup + ',"tail":['
        # Reserve room for closing + whitespace pad.
        closing = "]}"
        pad_needed = TARGET_BYTES - len(head.encode("ascii")) - len(closing.encode("ascii"))
        if pad_needed < 0:
            records = max(1, records // 2)
            continue
        filler_items = []
        filler_len = 0
        i = 0
        # Fill the tail array with small numbers, then whitespace-pad.
        while True:
            item = str(i % 10)
            extra = len(item) + (1 if filler_items else 0)
            if filler_len + extra + len(closing) + 64 > pad_needed:
                break
            filler_items.append(item)
            filler_len += extra
            i += 1
        text = head + ",".join(filler_items) + closing
        gap = TARGET_BYTES - len(text.encode("ascii"))
        if gap < 0:
            records = max(1, records - 50)
            continue
        text += " " * gap
        raw = text.encode("ascii")
        assert len(raw) == TARGET_BYTES, (len(raw), TARGET_BYTES)
        args.out.write_bytes(raw)
        print(f"wrote {args.out} ({len(raw)} bytes, records~{records})")
        return 0


if __name__ == "__main__":
    raise SystemExit(main())
