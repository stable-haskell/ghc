#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Scalar-model differential driver for the MEM180 Haskell corpus.

STATUS: runnable NOW (pure stdlib Python, no GHC/java/nix/network). The
Haskell corpus it models (VecOffAddrSlice/Entry) is blocked-on-producer-
adoption and parked unexecuted; this driver pins every arm's expected fold
so post-adoption native/JVM differential has an independent oracle, and it
lints the parked .hs sources for primop-name, coverage, geometry, and
entry-dispatch errors that GHC cannot catch until adoption.

Two independent evaluation paths must agree on every arm:

* simulate(): a bytearray interpreter executing each worker's fill/read/
  write/fold operations with explicit span arithmetic (regular byteOffset =
  index*B, As byteOffset = index*S, token-relative, in-bounds asserted,
  64-bit scaling overflow refused like Math.multiplyExact).
* closedform(): direct per-class arithmetic independent of the interpreter.

Plus source lints over the parked .hs files:

* every '#'-token is a known primop/type/literal/local (catches misspelled
  primop names without GHC);
* all 180 concrete vec-offaddr names appear at least once (coverage);
* every roundtrip worker's four witness-fold offsets equal {B,2B-1,2B,3B-1};
* entry arms are exactly 0..130 plus the default probe, every worker used;
* parentheses/braces/brackets balance on code lines.

Usage:
  python3 VecOffAddrScalarModel.py --outroot /tmp/nmem-hs-out
Exit 0 when simulation == closed form on all 131 arms and every lint passes;
exit 1 otherwise. Emits expected.json, coverage.json, lint.json to OUTROOT.
"""

from __future__ import annotations

import argparse
import json
import re
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
SLICE = HERE / "VecOffAddrSlice.hs"
ENTRY = HERE / "VecOffAddrEntry.hs"
NATIVEMAIN = HERE / "VecOffAddrNativeMain.hs"

MASK64 = (1 << 64) - 1
MAX_I64 = (1 << 63) - 1

# (ghc_elem, kind, lanes N, scalar bytes S). B = N*S. Order matches the
# pinned ROWS table in VecOffAddrEmitCheck.
SHAPES = [
    ("Int8", "I8x16", 16, 1), ("Int8", "I8x32", 32, 1), ("Int8", "I8x64", 64, 1),
    ("Int16", "I16x8", 8, 2), ("Int16", "I16x16", 16, 2), ("Int16", "I16x32", 32, 2),
    ("Int32", "I32x4", 4, 4), ("Int32", "I32x8", 8, 4), ("Int32", "I32x16", 16, 4),
    ("Int64", "I64x2", 2, 8), ("Int64", "I64x4", 4, 8), ("Int64", "I64x8", 8, 8),
    ("Word8", "W8x16", 16, 1), ("Word8", "W8x32", 32, 1), ("Word8", "W8x64", 64, 1),
    ("Word16", "W16x8", 8, 2), ("Word16", "W16x16", 16, 2), ("Word16", "W16x32", 32, 2),
    ("Word32", "W32x4", 4, 4), ("Word32", "W32x8", 8, 4), ("Word32", "W32x16", 16, 4),
    ("Word64", "W64x2", 2, 8), ("Word64", "W64x4", 4, 8), ("Word64", "W64x8", 8, 8),
    ("Float", "F32x4", 4, 4), ("Float", "F32x8", 8, 4), ("Float", "F32x16", 16, 4),
    ("Double", "F64x2", 2, 8), ("Double", "F64x4", 4, 8), ("Double", "F64x8", 8, 8),
]

# Worker-name element tag -> (ghc_elem, S).
ELEM = {
    "I8": ("Int8", 1), "I16": ("Int16", 2), "I32": ("Int32", 4), "I64": ("Int64", 8),
    "W8": ("Word8", 1), "W16": ("Word16", 2), "W32": ("Word32", 4), "W64": ("Word64", 8),
    "F32": ("Float", 4), "F64": ("Double", 8),
}


def concrete_names() -> set[str]:
    """All 180 concrete names (same rule as VecOffAddrEmitCheck.buildExpect)."""
    out: set[str] = set()
    for con, _, count, _ in [(e, k, n, s) for (e, k, n, s) in SHAPES]:
        vec = f"{con}X{count}"
        for verb in ("index", "read", "write"):
            out.add(f"{verb}{vec}OffAddr#")
            out.add(f"{verb}{con}OffAddrAs{vec}#")
    assert len(out) == 180, len(out)
    return out


def fill_byte(seed: int, i: int) -> int:
    """fillBytes lane: (seed + 31*i) mod 256."""
    return (seed + 31 * i) & 0xFF


def to_signed64(u: int) -> int:
    u &= MASK64
    return u - (1 << 64) if u > MAX_I64 else u


def scaled_span(token: int, index: int, scale: int, size: int, bound: int) -> tuple[int, int]:
    """byteOffset = index*scale with multiplyExact-style refusal; span in-bounds."""
    prod = index * scale
    if not -(1 << 63) <= prod <= MAX_I64:
        raise AssertionError(f"scaling overflow: index={index} scale={scale}")
    start = token + prod
    if not -(1 << 63) <= start <= MAX_I64:
        raise AssertionError(f"token+offset overflow: token={token} off={prod}")
    if start < 0 or start + size > bound:
        raise AssertionError(f"span [{start},{start + size}) outside [0,{bound})")
    return start, start + size


# ---------------------------------------------------------------------------
# Worker specs: ('rt', B, N, S, mode) | ('pat', lanes, width) | ('geo', ops).
# ---------------------------------------------------------------------------

def rt_specs() -> dict[str, tuple]:
    specs: dict[str, tuple] = {}
    for tag, (ghc_elem, s) in ELEM.items():
        for (e, kind, n, ss) in SHAPES:
            if e != ghc_elem or ss != s:
                continue
            b = n * s
            specs[f"rt{tag}x{n}Reg"] = ("rt", b, n, s, "reg")
            specs[f"rt{tag}x{n}As"] = ("rt", b, n, s, "as")
    assert len(specs) == 60, len(specs)
    return specs


# Pattern lanes as unsigned raw values + element width in bytes.
PAT_SPECS = {
    "patF32x4": ("pat", [0x7FC00001, 0x80000000, 0x00000000, 0xFF800000], 4),
    "patF64x2": ("pat", [0x7FF8000000000001, 0x8000000000000000], 8),
    "patI64x2": ("pat", [0x7FFFFFFFFFFFFFFF, 0x8000000000000001], 8),
    "patW32x4": ("pat", [0x00000000, 0xFFFFFFFF, 0x80000000, 0x12345678], 4),
}

# Geometry op lists. Ops: ('fill', n), ('read', mode, token, idx, B, S, var),
# ('write', mode, token, idx, B, S, var), ('foldbytes', [offsets]).
GEO_SPECS = {
    # W64x4 B=32 S=8: read -1 @64 -> [32,64); W1 reg0 [0,32); W2 reg1 [32,64).
    "geoNegReg": ("geo", 128, [
        ("fill", 128),
        ("read", "reg", 64, -1, 32, 8, "r"),
        ("write", "reg", 0, 0, 32, 8, "r"),
        ("read", "reg", 64, -1, 32, 8, "i"),
        ("write", "reg", 0, 1, 32, 8, "i"),
        ("foldbytes", [0, 31, 32, 63]),
    ]),
    # W64x4 As: read -8 @64 -> [0,32); W1 As0 [0,32); index -1 -> [56,88);
    # W2 As8 [64,96).
    "geoNegAs": ("geo", 128, [
        ("fill", 128),
        ("read", "as", 64, -8, 32, 8, "r"),
        ("write", "as", 0, 0, 32, 8, "r"),
        ("read", "as", 64, -1, 32, 8, "i"),
        ("write", "as", 0, 8, 32, 8, "i"),
        ("foldbytes", [0, 31, 64, 95]),
    ]),
    # I8x16 B=16: edge +16, read -1 -> [0,16); W1 reg1 [16,32); W2 reg2 [32,48).
    "geoNegExact": ("geo", 64, [
        ("fill", 64),
        ("read", "reg", 16, -1, 16, 1, "r"),
        ("write", "reg", 0, 1, 16, 1, "r"),
        ("read", "reg", 16, -1, 16, 1, "i"),
        ("write", "reg", 0, 2, 16, 1, "i"),
        ("foldbytes", [16, 31, 32, 47]),
    ]),
    # F32x8 B=32: size 96, read reg2 -> [64,96); W1 reg0; W2 reg1.
    "geoEndReg": ("geo", 96, [
        ("fill", 96),
        ("read", "reg", 0, 2, 32, 4, "r"),
        ("write", "reg", 0, 0, 32, 4, "r"),
        ("read", "reg", 0, 2, 32, 4, "i"),
        ("write", "reg", 0, 1, 32, 4, "i"),
        ("foldbytes", [0, 31, 32, 63]),
    ]),
    # F32x8 As N=8: read As16 -> [64,96); W1 As0; W2 As8.
    "geoEndAs": ("geo", 96, [
        ("fill", 96),
        ("read", "as", 0, 16, 32, 4, "r"),
        ("write", "as", 0, 0, 32, 4, "r"),
        ("read", "as", 0, 16, 32, 4, "i"),
        ("write", "as", 0, 8, 32, 4, "i"),
        ("foldbytes", [0, 31, 32, 63]),
    ]),
    # I32x8 B=32 S=4 N=8 alias: reg1 == As8 == [32,64); same-span rewrites.
    "geoAlias": ("geo", 256, [
        ("fill", 256),
        ("read", "reg", 0, 1, 32, 4, "r1"),
        ("read", "as", 0, 8, 32, 4, "rA"),
        ("write", "reg", 0, 2, 32, 4, "r1"),
        ("write", "as", 0, 16, 32, 4, "rA"),
        ("read", "reg", 0, 1, 32, 4, "i1"),
        ("read", "as", 0, 8, 32, 4, "iA"),
        ("write", "reg", 0, 3, 32, 4, "i1"),
        ("write", "as", 0, 24, 32, 4, "iA"),
        ("foldbytes", [64, 95, 96, 127]),
    ]),
    # I32x8 As shift: As0 [0,32), As1 [4,36); W1 As48 [192,224);
    # W2 As56 [224,256) exact-end.
    "geoShift": ("geo", 256, [
        ("fill", 256),
        ("read", "as", 0, 0, 32, 4, "r0"),
        ("read", "as", 0, 1, 32, 4, "r1"),
        ("write", "as", 0, 48, 32, 4, "r0"),
        ("write", "as", 0, 56, 32, 4, "r1"),
        ("foldbytes", [192, 223, 224, 255]),
    ]),
}


def simulate(spec: tuple, seed: int) -> int:
    """Path 1: bytearray interpreter with explicit span arithmetic."""
    if spec[0] == "rt":
        _, b, n, s, mode = spec
        mem = bytearray(256)
        for i in range(b):
            mem[i] = fill_byte(seed, i)
        # Primary span [0,B) via the mode's own index scaling.
        scale = b if mode == "reg" else s
        ps, pe = scaled_span(0, 0, scale, b, 256)
        assert (ps, pe) == (0, b)
        primary = bytes(mem[ps:pe])
        # W1 / W2 witness spans.
        w1 = (1, b) if mode == "reg" else (n, s)
        w2 = (2, b) if mode == "reg" else (2 * n, s)
        for idx, sc in (w1, w2):
            ws, we = scaled_span(0, idx, sc, b, 256)
            assert (ws, we) in ((b, 2 * b), (2 * b, 3 * b)), (ws, we)
            mem[ws:we] = primary
        return mem[b] + mem[2 * b - 1] + mem[2 * b] + mem[3 * b - 1]
    if spec[0] == "pat":
        _, lanes, width = spec
        mem = bytearray(256)
        for lane, val in enumerate(lanes):
            raw = val.to_bytes(width, "little")
            mem[lane * width:(lane + 1) * width] = raw
        b = len(lanes) * width
        primary = bytes(mem[0:b])
        mem[b:2 * b] = primary
        # Lane-by-lane scalar reads of the witness span, summed wrapping.
        total = 0
        for lane in range(len(lanes)):
            chunk = bytes(mem[b + lane * width:b + (lane + 1) * width])
            total = (total + int.from_bytes(chunk, "little")) & MASK64
        return to_signed64(total)
    if spec[0] == "geo":
        _, size, ops = spec
        mem = bytearray(size)
        env: dict[str, bytes] = {}
        fold = 0
        for op in ops:
            if op[0] == "fill":
                for i in range(op[1]):
                    mem[i] = fill_byte(seed, i)
            elif op[0] == "read":
                _, mode, token, idx, b, s, var = op
                a, e = scaled_span(token, idx, b if mode == "reg" else s, b, size)
                env[var] = bytes(mem[a:e])
            elif op[0] == "write":
                _, mode, token, idx, b, s, var = op
                a, e = scaled_span(token, idx, b if mode == "reg" else s, b, size)
                mem[a:e] = env[var]
            elif op[0] == "foldbytes":
                fold = sum(mem[o] for o in op[1])
        return fold
    raise AssertionError(f"unknown spec {spec[0]}")


def closedform(worker: str, spec: tuple, seed: int) -> int:
    """Path 2: direct arithmetic, independent of the interpreter."""
    if spec[0] == "rt":
        _, b, _, _, _ = spec
        return 2 * (fill_byte(seed, 0) + fill_byte(seed, b - 1))
    if spec[0] == "pat":
        _, lanes, _ = spec
        return to_signed64(sum(lanes))
    if spec[0] == "geo":
        fb = lambda i: fill_byte(seed, i)  # noqa: E731
        table = {
            # W1/W2 first+last fill positions per worker design.
            "geoNegReg": [32, 63, 32, 63],
            "geoNegAs": [0, 31, 56, 87],
            "geoNegExact": [0, 15, 0, 15],
            "geoEndReg": [64, 95, 64, 95],
            "geoEndAs": [64, 95, 64, 95],
            "geoAlias": [32, 63, 32, 63],
            "geoShift": [0, 31, 4, 35],
        }
        return sum(fb(i) for i in table[worker])
    raise AssertionError(f"unknown spec {spec[0]}")


# ---------------------------------------------------------------------------
# Entry parsing + source lints.
# ---------------------------------------------------------------------------

ARM_RE = re.compile(r"^\s*(\d+)#\s*->\s*(\w+)\s+(-?\d+)#\s*$")
HASH_TOKEN_RE = re.compile(r"[_A-Za-z][A-Za-z0-9_']*#(?:#)?")
INT_LIT_RE = re.compile(r"^\d+#$")
WORD_LIT_RE = re.compile(r"^\d+##$")

SCALAR_ELEMS = ["Int8", "Word8", "Int16", "Word16", "Int32", "Word32",
                "Int64", "Word64", "Float", "Double"]


def known_ids() -> set[str]:
    known = set(concrete_names())
    for elem in SCALAR_ELEMS:
        for verb in ("index", "read", "write"):
            known.add(f"{verb}{elem}OffAddr#")
    known.update([
        # Conversions / arithmetic.
        "int2Word#", "word2Int#", "wordToWord8#", "wordToWord32#",
        "wordToWord64#", "word8ToWord#", "word32ToWord#", "word64ToWord#",
        "castWord32ToFloat#", "castFloatToWord32#", "castWord64ToDouble#",
        "castDoubleToWord64#", "intToInt64#", "int64ToInt#",
        "+#", "-#", "*#", "==#",
        # Memory / address.
        "newPinnedByteArray#", "mutableByteArrayContents#", "plusAddr#",
        "realWorld#",
        # Types / constructors.
        "Int#", "Word#", "Word8#", "Word32#", "Word64#", "Addr#", "State#",
        "RealWorld", "Float#", "Double#", "Int64#", "I#",
        # Locals bound in Slice/Entry (reviewed; stems of worker temps).
        "seed#", "got#", "r0#", "r1#", "r2#", "r3#", "rA#", "a#", "b#", "c#",
        "d#", "i#", "n#", "_s#", "_#",
    ])
    return known


def strip_comments(text: str) -> str:
    return "\n".join(line.split("--", 1)[0] for line in text.splitlines())


def lint_hash_tokens(slice_text: str, entry_text: str, main_text: str) -> list[str]:
    known = known_ids()
    bad: list[str] = []
    for label, text in (("Slice", slice_text), ("Entry", entry_text), ("Main", main_text)):
        code = strip_comments(text)
        # Drop string literals (NativeMain " " only).
        code = re.sub(r'"[^"]*"', '""', code)
        for tok in sorted(set(HASH_TOKEN_RE.findall(code))):
            if tok in known or INT_LIT_RE.match(tok) or WORD_LIT_RE.match(tok):
                continue
            bad.append(f"{label}:{tok}")
    return bad


def lint_coverage(slice_text: str) -> tuple[dict[str, int], list[str]]:
    code = strip_comments(slice_text)
    counts = {name: code.count(name) for name in concrete_names()}
    missing = sorted(n for n, c in counts.items() if c == 0)
    return counts, missing


def lint_witness_offsets(slice_text: str, specs: dict[str, tuple]) -> list[str]:
    """Each rt worker's four fold offsets must be {B,2B-1,2B,3B-1} in order."""
    problems: list[str] = []
    blocks = re.split(r"^(\w+)\s*::\s*Int#\s*->\s*Int#\s*$", slice_text, flags=re.M)
    # blocks[0] is the header; then (name, body) pairs.
    bodies: dict[str, str] = {}
    for i in range(1, len(blocks) - 1, 2):
        bodies[blocks[i]] = blocks[i + 1]
    for worker, spec in specs.items():
        if spec[0] != "rt":
            continue
        _, b, _, _, _ = spec
        body = bodies.get(worker)
        if body is None:
            problems.append(f"{worker}: block not found")
            continue
        offs = [int(m.group(1)) for m in
                re.finditer(r"readWord8OffAddr#\s+addr\s+(\d+)#", body)]
        if offs != [b, 2 * b - 1, 2 * b, 3 * b - 1]:
            problems.append(f"{worker}: offsets {offs} != B={b} template")
    return problems


def parse_arms(entry_text: str) -> tuple[list[tuple[int, str, int]], list[str]]:
    arms: list[tuple[int, str, int]] = []
    problems: list[str] = []
    for line in strip_comments(entry_text).splitlines():
        m = ARM_RE.match(line)
        if m:
            arms.append((int(m.group(1)), m.group(2), int(m.group(3))))
    nums = [a for a, _, _ in arms]
    if nums != list(range(131)):
        problems.append(f"arms not exactly 0..130 (got {len(nums)} arms, "
                        f"min={min(nums) if nums else None} max={max(nums) if nums else None})")
    if "_# -> 987654321#" not in entry_text.replace(" ", ""):
        # Fallback: normalized comparison.
        norm = strip_comments(entry_text).replace(" ", "")
        if "_#->987654321#" not in norm:
            problems.append("default probe arm (_# -> 987654321#) missing")
    return arms, problems


def lint_pat_literals(slice_text: str) -> list[str]:
    """Cross-check parked pat-worker lane literals against PAT_SPECS.

    Pattern lanes are magic raw-bit constants; a mistyped decimal would
    diverge from the model only post-adoption. Extract the lane literals
    from each pat body and require exact agreement (modulo element width).
    """
    problems: list[str] = []
    blocks = re.split(r"^(\w+)\s*::\s*Int#\s*->\s*Int#\s*$", slice_text, flags=re.M)
    bodies: dict[str, str] = {}
    for i in range(1, len(blocks) - 1, 2):
        bodies[blocks[i]] = blocks[i + 1]
    for worker, (_, lanes, width) in PAT_SPECS.items():
        body = bodies.get(worker)
        if body is None:
            problems.append(f"{worker}: block not found")
            continue
        mask = (1 << (8 * width)) - 1
        if worker == "patF32x4":
            got = [int(x) & mask for x in
                   re.findall(r"int2Word#\s+\(?(-?\d+)#", body)]
        elif worker in ("patF64x2", "patW32x4"):
            got = [int(x) & mask for x in
                   re.findall(r"wordToWord(?:32|64)#\s+(\d+)##", body)]
        elif worker == "patI64x2":
            direct = [int(x) for x in re.findall(r"intToInt64#\s+(\d+)#", body)]
            negated = [int(x) for x in re.findall(r"\(0#\s*-#\s*(\d+)#\)", body)]
            got = [(v & mask) for v in direct] + [(-v) & mask for v in negated]
        else:
            problems.append(f"{worker}: no literal rule")
            continue
        if got != [v & mask for v in lanes]:
            problems.append(f"{worker}: lane literals {[hex(v) for v in got]} "
                            f"!= spec {[hex(v) for v in lanes]}")
    return problems


def lint_balance(label: str, text: str) -> list[str]:
    code = strip_comments(text)
    code = re.sub(r'"[^"]*"', '""', code)
    problems = []
    for left, right in (("(", ")"), ("[", "]"), ("{", "}")):
        if code.count(left) != code.count(right):
            problems.append(f"{label}: '{left}'x{code.count(left)} vs '{right}'x{code.count(right)}")
    return problems


def main() -> int:
    ap = argparse.ArgumentParser(description="VecOffAddr scalar-model differential driver")
    ap.add_argument("--outroot", default="/tmp/nmem-hs-out")
    args = ap.parse_args()
    outroot = Path(args.outroot)
    outroot.mkdir(parents=True, exist_ok=True)

    failures: list[str] = []
    specs = rt_specs()
    specs.update(PAT_SPECS)
    specs.update(GEO_SPECS)
    assert len(specs) == 71, len(specs)

    for path in (SLICE, ENTRY, NATIVEMAIN):
        if not path.is_file():
            print(f"missing source: {path}", file=sys.stderr)
            return 1
    slice_text = SLICE.read_text(encoding="utf-8")
    entry_text = ENTRY.read_text(encoding="utf-8")
    main_text = NATIVEMAIN.read_text(encoding="utf-8")

    # --- Arm evaluation: simulate() vs closedform() on all parsed arms. ---
    arms, arm_problems = parse_arms(entry_text)
    failures.extend(arm_problems)
    used: set[str] = set()
    expected: dict[str, dict] = {}
    for num, worker, arg in arms:
        used.add(worker)
        spec = specs.get(worker)
        if spec is None:
            failures.append(f"arm {num}: unknown worker {worker}")
            continue
        try:
            sim = simulate(spec, arg)
            closed = closedform(worker, spec, arg)
        except AssertionError as exc:
            failures.append(f"arm {num} {worker} {arg}: {exc}")
            continue
        if sim != closed:
            failures.append(f"arm {num} {worker} {arg}: sim={sim} closed={closed}")
            continue
        expected[str(num)] = {"worker": worker, "arg": arg, "fold": sim}
    unused = sorted(set(specs) - used - {"fillBytes"})
    if unused:
        failures.append(f"workers never referenced by entry: {unused}")

    # --- Source lints. ---
    bad_tokens = lint_hash_tokens(slice_text, entry_text, main_text)
    if bad_tokens:
        failures.append(f"unknown #-tokens: {bad_tokens}")
    counts, missing = lint_coverage(slice_text)
    if missing:
        failures.append(f"concrete names missing from Slice: {missing}")
    failures.extend(lint_witness_offsets(slice_text, specs))
    failures.extend(lint_pat_literals(slice_text))
    for label, text in (("Slice", slice_text), ("Entry", entry_text), ("Main", main_text)):
        failures.extend(lint_balance(label, text))

    # --- Emit. ---
    (outroot / "expected.json").write_text(
        json.dumps({"arms": expected, "count": len(expected)}, indent=1, sort_keys=True) + "\n",
        encoding="utf-8")
    (outroot / "coverage.json").write_text(
        json.dumps({"concrete_names": counts,
                    "covered": sum(1 for c in counts.values() if c > 0),
                    "total": len(counts)}, indent=1, sort_keys=True) + "\n",
        encoding="utf-8")
    lint_record = {"failures": failures,
                   "arms": len(expected),
                   "covered": sum(1 for c in counts.values() if c > 0)}
    (outroot / "lint.json").write_text(
        json.dumps(lint_record, indent=1, sort_keys=True) + "\n", encoding="utf-8")

    print(f"arms simulated: {len(expected)}/131, "
          f"concrete coverage: {lint_record['covered']}/180")
    if failures:
        print("FAILURES:")
        for f in failures:
            print(f"  - {f}")
        return 1
    print("scalar-model differential: all arms agree, all lints green")
    return 0


if __name__ == "__main__":
    sys.exit(main())
