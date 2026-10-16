#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Exact native-vs-JVM row comparison for the OffAddr byte+lane sweep.

Runnable NOW (pure stdlib Python): implements the heavy-window diff step
and self-tests its own logic on synthetic rows. Takes no GHC/java/nix.

Row discipline (both corpora): every oracle row is one ASCII line
"sel value" with a dense selector. The JVM consumer echoes each oracle
line only AFTER its own arm produced the identical value, then prints one
PASS trailer. Comparison is therefore exact line equality of the N oracle
rows plus an exact trailer match. There are no UNDEF rows: every corpus
span is in-bounds by construction (faulting arms would diverge by design
between native-unchecked and JVM fail-closed bounds, so they are absent).

Meaning preserved by the comparison:

* byte-offset: byte p0..p5 rows pin exact destination offsets
  (2B-1, S+B-1, 3B-1, 2S+B-1, B, 2B); lane rows pin lane*S offsets.
* alignment: ordinary spans scale by the full vector width B, As spans by
  the scalar element width S; the p1/p3 (As) vs p0/p2 (ordinary) pairs and
  the lane ordinary/As view pairs fail independently on mis-scaling.
* span: p2 pins the exact-end span (ordinary index 2 ends at 3B) and p6/p7
  pin the leading/trailing guard bytes (must be 0); a short write, an
  over-long write, or a clobbered guard fails its own row.
* lifetime: every arm allocates fresh 3B/3B+8 (byte) or 3B/B-matched
  (lane) buffers, so rows are independent; order-insensitive multiset
  comparison would be valid, but both sides iterate dense selectors so the
  check is the stricter line-wise equality.

Usage:
  python3 compare.py --kind byte --native native-byte.out --jvm jvm-byte.out
  python3 compare.py --kind lane --native native-lane.out --jvm jvm-lane.out
  python3 compare.py --selftest
Exit 0 on exact agreement, 1 on any mismatch, 2 on usage/shape errors.
"""

from __future__ import annotations

import argparse
import sys

# Pinned VecCarrier.Kind declaration order: (ghc_elem, lanes N, scalar bytes S).
BYTE_SHAPES = [
    ("Int8", 16, 1), ("Int8", 32, 1), ("Int8", 64, 1),
    ("Int16", 8, 2), ("Int16", 16, 2), ("Int16", 32, 2),
    ("Int32", 4, 4), ("Int32", 8, 4), ("Int32", 16, 4),
    ("Int64", 2, 8), ("Int64", 4, 8), ("Int64", 8, 8),
    ("Word8", 16, 1), ("Word8", 32, 1), ("Word8", 64, 1),
    ("Word16", 8, 2), ("Word16", 16, 2), ("Word16", 32, 2),
    ("Word32", 4, 4), ("Word32", 8, 4), ("Word32", 16, 4),
    ("Word64", 2, 8), ("Word64", 4, 8), ("Word64", 8, 8),
    ("Float", 4, 4), ("Float", 8, 4), ("Float", 16, 4),
    ("Double", 2, 8), ("Double", 4, 8), ("Double", 8, 8),
]

BYTE_PROBES = ("p0", "p1", "p2", "p3", "p4", "p5", "p6", "p7")

# Lane dispatch base table verified against VecOffAddrLaneEntry.entry:
# (base sel, worker suffix, lanes N). Row = base + view*N + lane.
LANE_BASES = [
    (0, "Int8X16", 16), (32, "Int16X8", 8), (48, "Int32X4", 4),
    (56, "Int64X2", 2), (60, "Int8X32", 32), (124, "Int16X16", 16),
    (156, "Int32X8", 8), (172, "Int64X4", 4), (180, "Int8X64", 64),
    (308, "Int16X32", 32), (372, "Int32X16", 16), (404, "Int64X8", 8),
    (420, "Word8X16", 16), (452, "Word16X8", 8), (468, "Word32X4", 4),
    (476, "Word64X2", 2), (480, "Word8X32", 32), (544, "Word16X16", 16),
    (576, "Word32X8", 8), (592, "Word64X4", 4), (600, "Word8X64", 64),
    (728, "Word16X32", 32), (792, "Word32X16", 16), (824, "Word64X8", 8),
    (840, "FloatX4", 4), (848, "DoubleX2", 2), (852, "FloatX8", 8),
    (868, "DoubleX4", 4), (876, "FloatX16", 16), (908, "DoubleX8", 8),
]

CONTRACTS = {
    "byte": {"rows": 241, "trailer": "vecoffaddr-byte PASS 241x2"},
    "lane": {"rows": 925, "trailer": "vecoffaddr-lane PASS 925x2"},
}


def decode_byte(sel: int) -> str:
    if sel == 240:
        return "default probe (must be -1)"
    k, p = divmod(sel, 8)
    elem, lanes, s = BYTE_SHAPES[k]
    b = lanes * s
    offs = [2 * b - 1, s + b - 1, 3 * b - 1, 2 * s + b - 1,
            b, 2 * b, 0, 3 * b]
    kinds = ("ordinary read/write last byte", "As read/write last byte",
             "ordinary index/write exact end", "As index/write last byte",
             "final overwrite-chain byte", "final ordinary-index byte",
             "leading guard (must be 0)", "trailing guard (must be 0)")
    return (f"byte{elem}X{lanes} seed={k + 11} {BYTE_PROBES[p]} "
            f"dst[{offs[p]}] ({kinds[p]}, B={b} S={s})")


def decode_lane(sel: int) -> str:
    if sel == 924:
        return "default probe (must be -1)"
    for i, (base, worker, n) in enumerate(LANE_BASES):
        end = LANE_BASES[i + 1][0] if i + 1 < len(LANE_BASES) else 924
        if base <= sel < end:
            view, lane = divmod(sel - base, n)
            vname = "ordinary" if view == 0 else "As"
            return (f"lane{worker} view={vname} lane={lane} "
                    f"(sel={sel} base={base} N={n})")
    return f"sel={sel} OUT OF RANGE"


def parse_rows(path: str, rows: int, label: str) -> list[str]:
    try:
        with open(path, encoding="utf-8") as fh:
            lines = fh.read().splitlines()
    except OSError as e:
        print(f"{label}: cannot read {path}: {e}", file=sys.stderr)
        raise SystemExit(2)
    if len(lines) < rows:
        print(f"{label}: row count {len(lines)} < {rows}", file=sys.stderr)
        raise SystemExit(1)
    dense = lines[:rows]
    for i, line in enumerate(dense):
        parts = line.split(" ")
        if len(parts) != 2:
            print(f"{label}: malformed row {i}: {line!r}", file=sys.stderr)
            raise SystemExit(1)
        try:
            sel = int(parts[0])
            int(parts[1])
        except ValueError:
            print(f"{label}: non-integer row {i}: {line!r}", file=sys.stderr)
            raise SystemExit(1)
        if sel != i:
            print(f"{label}: selector {sel} != line index {i}",
                  file=sys.stderr)
            raise SystemExit(1)
    if dense[-1] != f"{rows - 1} -1":
        print(f"{label}: default probe row {dense[-1]!r} != "
              f"{rows - 1} -1", file=sys.stderr)
        raise SystemExit(1)
    return lines


def compare(kind: str, native_path: str, jvm_path: str) -> int:
    rows = CONTRACTS[kind]["rows"]
    trailer = CONTRACTS[kind]["trailer"]
    decode = decode_byte if kind == "byte" else decode_lane
    native = parse_rows(native_path, rows, "native")
    jvm = parse_rows(jvm_path, rows, "jvm-oracle")
    failures = 0
    for i in range(rows):
        if jvm[i] != native[i]:
            print(f"mismatch row {i}: native {native[i]!r} jvm {jvm[i]!r} "
                  f"[{decode(i)}]")
            failures += 1
            if failures >= 5:
                print("... (further mismatches suppressed)")
                break
    tail = jvm[rows:]
    if tail != [trailer]:
        print(f"trailer mismatch: got {tail!r} want [{trailer!r}]")
        failures += 1
    if failures:
        return 1
    print(f"{kind}: exact agreement on {rows} oracle rows + trailer")
    return 0


def selftest() -> int:
    import tempfile
    from pathlib import Path

    failures = 0

    def check(name: str, kind: str, nrows: int, mutate=None,
              trailer_ok=True, want=0) -> None:
        nonlocal failures
        rows = [f"{i} {(i * 37 + 11) & 0xFF}" for i in range(nrows - 1)]
        rows.append(f"{nrows - 1} -1")
        native = "\n".join(rows) + "\n"
        jrows = list(rows)
        if mutate == "value":
            jrows[3] = "3 999"
        elif mutate == "selector":
            jrows[3] = "999 0"
        elif mutate == "drop":
            jrows = jrows[:-2] + jrows[-1:]
        jvm = "\n".join(jrows) + "\n"
        jvm += (CONTRACTS[kind]["trailer"] if trailer_ok else "bogus") + "\n"
        with tempfile.TemporaryDirectory() as tmp:
            n, j = Path(tmp) / "n.out", Path(tmp) / "j.out"
            n.write_text(native)
            j.write_text(jvm)
            try:
                got = compare(kind, str(n), str(j))
            except SystemExit as e:
                got = int(e.code or 0)
        status = "ok" if got == want else "UNEXPECTED"
        if got != want:
            failures += 1
        print(f"selftest {name}: got={got} want={want} [{status}]")

    check("byte-pass", "byte", 241, want=0)
    check("byte-value-mismatch", "byte", 241, mutate="value", want=1)
    check("byte-selector-mismatch", "byte", 241, mutate="selector", want=1)
    check("byte-short", "byte", 241, mutate="drop", want=1)
    check("byte-trailer", "byte", 241, trailer_ok=False, want=1)
    check("lane-pass", "lane", 925, want=0)
    check("lane-value-mismatch", "lane", 925, mutate="value", want=1)
    # Decode spot checks against the pinned contracts.
    d = decode_byte(0)
    assert "byteInt8X16" in d and "seed=11" in d and "dst[31]" in d, d
    d = decode_lane(0)
    assert "laneInt8X16" in d and "ordinary" in d, d
    d = decode_lane(923)
    assert "laneDoubleX8" in d and "lane=7" in d, d
    print("selftest decode: ok")
    print("selftest FAIL" if failures else "selftest PASS")
    return 1 if failures else 0


def main() -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("--kind", choices=("byte", "lane"))
    ap.add_argument("--native")
    ap.add_argument("--jvm")
    ap.add_argument("--selftest", action="store_true")
    args = ap.parse_args()
    if args.selftest:
        return selftest()
    if not (args.kind and args.native and args.jvm):
        ap.error("--kind/--native/--jvm are required (or --selftest)")
    return compare(args.kind, args.native, args.jvm)


if __name__ == "__main__":
    raise SystemExit(main())
