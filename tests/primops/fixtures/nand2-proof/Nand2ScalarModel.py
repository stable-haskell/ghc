#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Scalar-model differential driver for the NAND2 Haskell corpus.

STATUS: staged (runnable pure stdlib Python, no GHC/java/nix/network).
The Haskell corpus it models (Nand2Slice/Entry) is blocked-on-nand-
adoption and parked unexecuted; this driver pins every arm's expected
fold so post-adoption native/JVM differential has an independent oracle,
and it lints the parked .hs sources for primop-name, coverage, shape,
and entry-dispatch errors that GHC cannot catch until adoption. The
authoring lane (Lane D) performed no execution; the coordinator runs all
qualification.

Two independent evaluation paths must agree on every arm:

* simulate(): a cell-array interpreter executing each worker's
  allocate/write/NAND/read/fold operations with explicit unsigned cells
  and signed-64 folds (array index in machine words, Addr lane 0).
* closedform(): direct per-class arithmetic independent of the
  interpreter.

Plus source lints over the parked .hs files:

* every '#'-token is a known primop/type/literal/local (catches
  misspelled primop names without GHC);
* both fetchNand names appear (coverage);
* every worker body matches its structural shape (allocator, init
  literal, index, operand binding, final read, fold, touch);
* entry arms are exactly 0..24 plus the default probe, every worker used;
* default probe and launcher ranges agree across Entry/NativeMain/Model/ModelMain;
* parentheses/braces/brackets balance on code lines;
* no fetch* primop other than the two NAND names is referenced.

Usage:
  python3 Nand2ScalarModel.py --outroot /tmp/nand2-proof-out
Exit 0 when simulation == closed form on all 25 arms and every lint
passes; exit 1 otherwise. Emits expected.json, coverage.json, lint.json
to OUTROOT.
"""

from __future__ import annotations

import argparse
import json
import re
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
SLICE = HERE / "Nand2Slice.hs"
ENTRY = HERE / "Nand2Entry.hs"
NATIVEMAIN = HERE / "Nand2NativeMain.hs"
MODEL = HERE / "Nand2Model.hs"
MODELMAIN = HERE / "Nand2ModelMain.hs"

MASK64 = (1 << 64) - 1
MAX_I64 = (1 << 63) - 1
MIN_I64 = -(1 << 63)

# Alternating nibble masks (complementary): 0x0F0F... / 0xF0F0....
ALT0 = 1085102592571150095
ALT1 = -1085102592571150096
# Adjacent-cell sentinel values.
SENT1 = 1111111111111111111
SENT2 = 2222222222222222222
# First operand of the sequential workers (the second is the arm arg).
SEQ_K1 = ALT0
# Retained default probe (must equal the Nand2Entry fallthrough).
DEFAULT_PROBE = 987654321
MAX_ARM = 24


def concrete_names() -> set[str]:
    """The two D5 fetchNand names (NAND2)."""
    return {"fetchNandIntArray#", "fetchNandWordAddr#"}


def to_unsigned64(v: int) -> int:
    return v & MASK64


def to_signed64(u: int) -> int:
    u &= MASK64
    return u - (1 << 64) if u > MAX_I64 else u


def add64(*vs: int) -> int:
    total = 0
    for v in vs:
        total = (total + to_unsigned64(v)) & MASK64
    return to_signed64(total)


def nand_new(old: int, operand: int) -> int:
    """D5 update: new = ~(old & operand); the caller keeps old. Int/Word
    interpretation differs, never the bitwise update."""
    return to_signed64(~(to_unsigned64(old) & to_unsigned64(operand)) & MASK64)


# ---------------------------------------------------------------------------
# Worker specs: ('arr', rep, index, init) | ('addr', init)
#   | ('seq-arr', rep, index, init, k1) | ('seq-addr', init, k1)
#   | ('guard-arr', rep, index, init, guards) | ('guard-addr', init, guards).
# Guards are ((cell, value), ...) pairs: word index for arrays, byte lane
# offset for Addr. rep is 'heap' or 'pinned' (arrays only).
# ---------------------------------------------------------------------------

def nand_specs() -> dict[str, tuple]:
    specs: dict[str, tuple] = {}
    inits = [("Zero", 0), ("Ones", -1), ("Max", MAX_I64), ("Min", MIN_I64),
             ("Alt0", ALT0), ("Alt1", ALT1)]
    for tag, init in inits:
        specs[f"nh{tag}"] = ("arr", "heap", 0, init)
        specs[f"np{tag}"] = ("arr", "pinned", 0, init)
        specs[f"na{tag}"] = ("addr", init)
    specs["nxHeap2"] = ("arr", "heap", 2, ALT1)
    specs["nxPin3"] = ("arr", "pinned", 3, MAX_I64)
    specs["nsHeap"] = ("seq-arr", "heap", 0, 0, SEQ_K1)
    specs["nsPin"] = ("seq-arr", "pinned", 0, 0, SEQ_K1)
    specs["nsAddr"] = ("seq-addr", 0, SEQ_K1)
    specs["ngHeap"] = ("guard-arr", "heap", 2, 0, ((1, SENT1), (3, SENT2)))
    specs["ngAddr"] = ("guard-addr", 0, ((8, SENT1), (16, SENT2)))
    assert len(specs) == 25, len(specs)
    return specs


def spec_init(spec: tuple) -> int:
    kind = spec[0]
    if kind == "arr":
        return spec[3]
    if kind == "addr":
        return spec[1]
    if kind == "seq-arr":
        return spec[3]
    if kind == "seq-addr":
        return spec[1]
    if kind == "guard-arr":
        return spec[3]
    if kind == "guard-addr":
        return spec[1]
    raise AssertionError(f"unknown spec {kind}")


def spec_k1(spec: tuple) -> int:
    kind = spec[0]
    if kind == "seq-arr":
        return spec[4]
    if kind == "seq-addr":
        return spec[2]
    raise AssertionError(f"no k1 for {kind}")


def simulate(spec: tuple, arg: int) -> int:
    """Path 1: cell-array interpreter with explicit unsigned cells."""
    kind = spec[0]
    if kind == "arr":
        _, _, index, init = spec
        mem = [0, 0, 0, 0]
        mem[index] = to_unsigned64(init)
        old = mem[index]
        mem[index] = to_unsigned64(nand_new(to_signed64(old), arg))
        new = mem[index]
        return add64(to_signed64(old), to_signed64(new))
    if kind == "addr":
        _, init = spec
        cell = to_unsigned64(init)
        old = cell
        cell = to_unsigned64(nand_new(to_signed64(old), arg))
        return add64(to_signed64(old), to_signed64(cell))
    if kind == "seq-arr":
        _, _, index, init, k1 = spec
        mem = [0, 0, 0, 0]
        mem[index] = to_unsigned64(init)
        old1 = mem[index]
        mem[index] = to_unsigned64(nand_new(to_signed64(old1), k1))
        old2 = mem[index]
        mem[index] = to_unsigned64(nand_new(to_signed64(old2), arg))
        final = mem[index]
        return add64(to_signed64(old1), to_signed64(old2), to_signed64(final))
    if kind == "seq-addr":
        _, init, k1 = spec
        cell = to_unsigned64(init)
        old1 = cell
        cell = to_unsigned64(nand_new(to_signed64(old1), k1))
        old2 = cell
        cell = to_unsigned64(nand_new(to_signed64(old2), arg))
        return add64(to_signed64(old1), to_signed64(old2), to_signed64(cell))
    if kind == "guard-arr":
        _, _, index, init, guards = spec
        mem = [0, 0, 0, 0]
        for gi, sv in guards:
            mem[gi] = to_unsigned64(sv)
        mem[index] = to_unsigned64(init)
        old = mem[index]
        mem[index] = to_unsigned64(nand_new(to_signed64(old), arg))
        new = mem[index]
        checks = [1 if mem[gi] == to_unsigned64(sv) else 0 for gi, sv in guards]
        return add64(to_signed64(old), to_signed64(new), sum(checks))
    if kind == "guard-addr":
        _, init, guards = spec
        lanes = {0: 0, 8: 0, 16: 0, 24: 0}
        for off, sv in guards:
            lanes[off] = to_unsigned64(sv)
        lanes[0] = to_unsigned64(init)
        old = lanes[0]
        lanes[0] = to_unsigned64(nand_new(to_signed64(old), arg))
        new = lanes[0]
        checks = [1 if lanes[off] == to_unsigned64(sv) else 0 for off, sv in guards]
        return add64(to_signed64(old), to_signed64(new), sum(checks))
    raise AssertionError(f"unknown spec {kind}")


def closedform(worker: str, spec: tuple, arg: int) -> int:
    """Path 2: direct arithmetic, independent of the interpreter."""
    kind = spec[0]
    if kind in ("arr", "addr"):
        init = spec_init(spec)
        return add64(init, nand_new(init, arg))
    if kind in ("seq-arr", "seq-addr"):
        init, k1 = spec_init(spec), spec_k1(spec)
        o1 = init
        c1 = nand_new(o1, k1)
        o2 = c1
        f = nand_new(o2, arg)
        return add64(o1, o2, f)
    if kind in ("guard-arr", "guard-addr"):
        init = spec_init(spec)
        return add64(init, nand_new(init, arg), 2)
    raise AssertionError(f"unknown spec {kind}")


# ---------------------------------------------------------------------------
# Entry parsing + source lints.
# ---------------------------------------------------------------------------

# Arm lines allow the parenthesized-negative idiom: `1# -> nhOnes (-1#)`.
ARM_RE = re.compile(r"^\s*(\d+)#\s*->\s*(\w+)\s+(?:\(\s*)?(-?\d+)#(?:\s*\))?\s*$")
HASH_TOKEN_RE = re.compile(r"[_A-Za-z][A-Za-z0-9_']*#(?:#)?")
INT_LIT_RE = re.compile(r"^\d+#$")
WORD_LIT_RE = re.compile(r"^\d+##$")
FETCH_RE = re.compile(r"fetch[A-Za-z0-9_']*#")


def known_ids() -> set[str]:
    known = set(concrete_names())
    known.update([
        # Array / Addr memory.
        "newByteArray#", "newPinnedByteArray#", "mutableByteArrayContents#",
        "writeIntArray#", "readIntArray#", "atomicReadIntArray#",
        "atomicWriteWordAddr#", "atomicReadWordAddr#", "plusAddr#",
        "touch#", "realWorld#",
        # Conversions / arithmetic.
        "int2Word#", "word2Int#",
        "+#", "-#", "==#",
        # Types / constructors.
        "Addr#", "Int#", "Word#", "State#", "RealWorld",
        "MutableByteArray#", "I#",
        # Locals bound in Slice/Entry (reviewed; worker temps).
        "k#", "k2#", "m#", "m2#", "old#", "new#", "old1#", "old2#",
        "w#", "w1#", "w2#", "r#", "g1#", "g3#", "_#",
    ])
    return known


def strip_comments(text: str) -> str:
    return "\n".join(line.split("--", 1)[0] for line in text.splitlines())


def lint_hash_tokens(*texts: tuple[str, str]) -> list[str]:
    known = known_ids()
    bad: list[str] = []
    for label, text in texts:
        code = strip_comments(text)
        # Drop string literals (launchers' " " only).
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


def _init_pat(init: int) -> str:
    """Regex for the slice init literal: bare, parenthesized-negative, or
    the MIN subtraction template."""
    if init == MIN_I64:
        return r"\(-9223372036854775807# -# 1#\)"
    if init < 0:
        return rf"\({init}#\)"
    return rf"{init}#"


def _bodies(slice_text: str) -> dict[str, str]:
    blocks = re.split(r"^(\w+)\s*::\s*Int#\s*->\s*Int#\s*$", slice_text, flags=re.M)
    bodies: dict[str, str] = {}
    for i in range(1, len(blocks) - 1, 2):
        bodies[blocks[i]] = blocks[i + 1]
    return bodies


def lint_worker_shapes(slice_text: str, specs: dict[str, tuple]) -> list[str]:
    """Each worker body must match its structural shape: allocator, init
    literal, index, operand binding, final read, fold, and touch."""
    problems: list[str] = []
    bodies = _bodies(strip_comments(slice_text))
    for worker, spec in specs.items():
        body = bodies.get(worker)
        if body is None:
            problems.append(f"{worker}: block not found")
            continue
        if slice_text.count(f"NOINLINE {worker}") != 1:
            problems.append(f"{worker}: want exactly one NOINLINE pragma")
        kind = spec[0]
        is_arr_family = kind in ("arr", "seq-arr", "guard-arr")
        want_arr = "fetchNandIntArray#"
        want_word = "fetchNandWordAddr#"
        if is_arr_family:
            if body.count(want_word) != 0:
                problems.append(f"{worker}: Addr NAND op in array worker")
        else:
            if body.count(want_arr) != 0:
                problems.append(f"{worker}: array NAND op in Addr worker")
        if not re.search(rf"touch#\s+arr\s+s\d+\b", body):
            problems.append(f"{worker}: touch# missing")
        init = spec_init(spec)
        ipat = _init_pat(init)
        if kind == "arr":
            _, rep, index, _ = spec
            alloc = "newByteArray#" if rep == "heap" else "newPinnedByteArray#"
            if len(re.findall(rf"case\s+{alloc}\s+32#\s+realWorld#\s+of", body)) != 1:
                problems.append(f"{worker}: allocator shape")
            if len(re.findall(rf"writeIntArray#\s+arr\s+{index}#\s+{ipat}\s+s1\b", body)) != 1:
                problems.append(f"{worker}: init write shape")
            if body.count("writeIntArray#") != 1:
                problems.append(f"{worker}: want exactly one init write")
            if len(re.findall(rf"fetchNandIntArray#\s+arr\s+{index}#\s+k#\s+s2\b", body)) != 1:
                problems.append(f"{worker}: fetch shape")
            if body.count("fetchNandIntArray#") != 1:
                problems.append(f"{worker}: want exactly one fetch")
            if len(re.findall(rf"atomicReadIntArray#\s+arr\s+{index}#\s+s3\b", body)) != 1:
                problems.append(f"{worker}: final read shape")
            if "old# +# new#" not in body:
                problems.append(f"{worker}: fold shape")
        elif kind == "addr":
            if len(re.findall(r"case\s+newPinnedByteArray#\s+32#\s+realWorld#\s+of", body)) != 1:
                problems.append(f"{worker}: allocator shape")
            if body.count("mutableByteArrayContents# arr") != 1:
                problems.append(f"{worker}: contents shape")
            if len(re.findall(rf"atomicWriteWordAddr#\s+addr\s+\(int2Word#\s+{ipat}\)\s+s1\b", body)) != 1:
                problems.append(f"{worker}: init write shape")
            if len(re.findall(r"fetchNandWordAddr#\s+addr\s+\(int2Word#\s+m#\)\s+s2\b", body)) != 1:
                problems.append(f"{worker}: fetch shape")
            if body.count("fetchNandWordAddr#") != 1:
                problems.append(f"{worker}: want exactly one fetch")
            if len(re.findall(r"atomicReadWordAddr#\s+addr\s+s3\b", body)) != 1:
                problems.append(f"{worker}: final read shape")
            if "word2Int# w# +# word2Int# r#" not in body:
                problems.append(f"{worker}: fold shape")
        elif kind == "seq-arr":
            _, rep, index, _, k1 = spec
            alloc = "newByteArray#" if rep == "heap" else "newPinnedByteArray#"
            if len(re.findall(rf"case\s+{alloc}\s+32#\s+realWorld#\s+of", body)) != 1:
                problems.append(f"{worker}: allocator shape")
            if len(re.findall(rf"writeIntArray#\s+arr\s+{index}#\s+{ipat}\s+s1\b", body)) != 1:
                problems.append(f"{worker}: init write shape")
            if len(re.findall(rf"fetchNandIntArray#\s+arr\s+{index}#\s+{k1}#\s+s2\b", body)) != 1:
                problems.append(f"{worker}: first fetch shape")
            if len(re.findall(rf"fetchNandIntArray#\s+arr\s+{index}#\s+k2#\s+s3\b", body)) != 1:
                problems.append(f"{worker}: second fetch shape")
            if body.count("fetchNandIntArray#") != 2:
                problems.append(f"{worker}: want exactly two fetches")
            if len(re.findall(rf"atomicReadIntArray#\s+arr\s+{index}#\s+s4\b", body)) != 1:
                problems.append(f"{worker}: final read shape")
            if "old1# +# old2# +# new#" not in body:
                problems.append(f"{worker}: fold shape")
        elif kind == "seq-addr":
            if len(re.findall(r"case\s+newPinnedByteArray#\s+32#\s+realWorld#\s+of", body)) != 1:
                problems.append(f"{worker}: allocator shape")
            if len(re.findall(rf"atomicWriteWordAddr#\s+addr\s+\(int2Word#\s+{ipat}\)\s+s1\b", body)) != 1:
                problems.append(f"{worker}: init write shape")
            _, _, k1 = spec
            if len(re.findall(rf"fetchNandWordAddr#\s+addr\s+\(int2Word#\s+{k1}#\)\s+s2\b", body)) != 1:
                problems.append(f"{worker}: first fetch shape")
            if len(re.findall(r"fetchNandWordAddr#\s+addr\s+\(int2Word#\s+m2#\)\s+s3\b", body)) != 1:
                problems.append(f"{worker}: second fetch shape")
            if body.count("fetchNandWordAddr#") != 2:
                problems.append(f"{worker}: want exactly two fetches")
            if len(re.findall(r"atomicReadWordAddr#\s+addr\s+s4\b", body)) != 1:
                problems.append(f"{worker}: final read shape")
            if "word2Int# w1# +# word2Int# w2# +# word2Int# r#" not in body:
                problems.append(f"{worker}: fold shape")
        elif kind == "guard-arr":
            _, rep, index, _, guards = spec
            alloc = "newByteArray#" if rep == "heap" else "newPinnedByteArray#"
            if len(re.findall(rf"case\s+{alloc}\s+32#\s+realWorld#\s+of", body)) != 1:
                problems.append(f"{worker}: allocator shape")
            for gi, sv in guards:
                if len(re.findall(rf"writeIntArray#\s+arr\s+{gi}#\s+{sv}#\s+s\d+\b", body)) != 1:
                    problems.append(f"{worker}: guard{gi} write shape")
                if len(re.findall(rf"(?<![A-Za-z])readIntArray#\s+arr\s+{gi}#\s+s\d+\b", body)) != 1:
                    problems.append(f"{worker}: guard{gi} read shape")
                if len(re.findall(rf"\(g1#\s+==#\s+{SENT1}#\)" if gi == 1 else rf"\(g3#\s+==#\s+{SENT2}#\)", body)) != 1:
                    problems.append(f"{worker}: guard{gi} fold shape")
            if len(re.findall(rf"writeIntArray#\s+arr\s+{index}#\s+{ipat}\s+s3\b", body)) != 1:
                problems.append(f"{worker}: target init shape")
            if body.count("writeIntArray#") != 3:
                problems.append(f"{worker}: want exactly three writes")
            if len(re.findall(rf"fetchNandIntArray#\s+arr\s+{index}#\s+k#\s+s4\b", body)) != 1:
                problems.append(f"{worker}: fetch shape")
            if len(re.findall(rf"atomicReadIntArray#\s+arr\s+{index}#\s+s5\b", body)) != 1:
                problems.append(f"{worker}: final read shape")
            if "old# +# new#" not in body:
                problems.append(f"{worker}: fold shape")
        elif kind == "guard-addr":
            _, _, guards = spec
            if len(re.findall(r"case\s+newPinnedByteArray#\s+32#\s+realWorld#\s+of", body)) != 1:
                problems.append(f"{worker}: allocator shape")
            for off, sv in guards:
                if len(re.findall(rf"atomicWriteWordAddr#\s+\(addr\s+`plusAddr#`\s+{off}#\)\s+\(int2Word#\s+{sv}#\)\s+s\d+\b", body)) != 1:
                    problems.append(f"{worker}: guard@{off} write shape")
                if len(re.findall(rf"atomicReadWordAddr#\s+\(addr\s+`plusAddr#`\s+{off}#\)\s+s\d+\b", body)) != 1:
                    problems.append(f"{worker}: guard@{off} read shape")
            if len(re.findall(rf"\(word2Int#\s+g1#\s+==#\s+{SENT1}#\)", body)) != 1:
                problems.append(f"{worker}: guard fold shape g1")
            if len(re.findall(rf"\(word2Int#\s+g3#\s+==#\s+{SENT2}#\)", body)) != 1:
                problems.append(f"{worker}: guard fold shape g3")
            if len(re.findall(rf"atomicWriteWordAddr#\s+addr\s+\(int2Word#\s+{ipat}\)\s+s3\b", body)) != 1:
                problems.append(f"{worker}: target init shape")
            if body.count("atomicWriteWordAddr#") != 3:
                problems.append(f"{worker}: want exactly three writes")
            if len(re.findall(r"fetchNandWordAddr#\s+addr\s+\(int2Word#\s+m#\)\s+s4\b", body)) != 1:
                problems.append(f"{worker}: fetch shape")
            if len(re.findall(r"atomicReadWordAddr#\s+addr\s+s5\b", body)) != 1:
                problems.append(f"{worker}: final read shape")
            if body.count("atomicReadWordAddr#") != 3:
                problems.append(f"{worker}: want exactly three reads")
            if "word2Int# w# +# word2Int# r#" not in body:
                problems.append(f"{worker}: fold shape")
        else:
            problems.append(f"{worker}: unknown spec kind {kind}")
    return problems


def parse_arms(entry_text: str) -> tuple[list[tuple[int, str, int]], list[str]]:
    arms: list[tuple[int, str, int]] = []
    problems: list[str] = []
    for line in strip_comments(entry_text).splitlines():
        m = ARM_RE.match(line)
        if m:
            arms.append((int(m.group(1)), m.group(2), int(m.group(3))))
    nums = [a for a, _, _ in arms]
    if nums != list(range(MAX_ARM + 1)):
        problems.append(f"arms not exactly 0..{MAX_ARM} (got {len(nums)} arms, "
                        f"min={min(nums) if nums else None} max={max(nums) if nums else None})")
    norm = strip_comments(entry_text).replace(" ", "")
    if f"_#-> {DEFAULT_PROBE}#".replace(" ", "") not in norm:
        problems.append(f"default probe arm (_# -> {DEFAULT_PROBE}#) missing")
    return arms, problems


def lint_defaults(entry_text: str, native_text: str,
                  model_text: str, modelmain_text: str) -> list[str]:
    """Default probe and launcher ranges agree across all four files."""
    problems: list[str] = []
    codes = {label: strip_comments(t).replace(" ", "")
             for label, t in (("Entry", entry_text), ("NativeMain", native_text),
                              ("Model", model_text), ("ModelMain", modelmain_text))}
    if codes["Entry"].count(str(DEFAULT_PROBE)) != 1:
        problems.append("Entry: default probe literal not exactly once")
    if f"defaultProbe={DEFAULT_PROBE}" not in codes["Model"]:
        problems.append("Model: defaultProbe literal mismatch")
    want_range = f"[0..{MAX_ARM + 1}]"
    for label in ("NativeMain", "ModelMain"):
        if want_range not in codes[label]:
            problems.append(f"{label}: launcher range {want_range} missing")
    return problems


def lint_no_other_fetch(slice_text: str, entry_text: str) -> list[str]:
    """The corpus references no fetch* primop beyond the two NAND names.
    Comments may name others (as this docstring names fetch*)."""
    allowed = concrete_names()
    bad: list[str] = []
    for label, text in (("Slice", slice_text), ("Entry", entry_text)):
        for tok in sorted(set(FETCH_RE.findall(strip_comments(text)))):
            if tok not in allowed:
                bad.append(f"{label}:{tok}")
    return bad


def lint_balance(label: str, text: str) -> list[str]:
    code = strip_comments(text)
    code = re.sub(r'"[^"]*"', '""', code)
    problems = []
    for left, right in (("(", ")"), ("[", "]"), ("{", "}")):
        if code.count(left) != code.count(right):
            problems.append(f"{label}: '{left}'x{code.count(left)} vs '{right}'x{code.count(right)}")
    return problems


def main() -> int:
    ap = argparse.ArgumentParser(description="Nand2 scalar-model differential driver")
    ap.add_argument("--outroot", default="/tmp/nand2-proof-out")
    args = ap.parse_args()
    outroot = Path(args.outroot)
    outroot.mkdir(parents=True, exist_ok=True)

    failures: list[str] = []
    specs = nand_specs()
    assert len(specs) == 25, len(specs)

    for path in (SLICE, ENTRY, NATIVEMAIN, MODEL, MODELMAIN):
        if not path.is_file():
            print(f"missing source: {path}", file=sys.stderr)
            return 1
    slice_text = SLICE.read_text(encoding="utf-8")
    entry_text = ENTRY.read_text(encoding="utf-8")
    main_text = NATIVEMAIN.read_text(encoding="utf-8")
    model_text = MODEL.read_text(encoding="utf-8")
    modelmain_text = MODELMAIN.read_text(encoding="utf-8")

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
    unused = sorted(set(specs) - used)
    if unused:
        failures.append(f"workers never referenced by entry: {unused}")

    # --- Source lints. ---
    bad_tokens = lint_hash_tokens(("Slice", slice_text), ("Entry", entry_text),
                                  ("Main", main_text), ("Model", model_text),
                                  ("ModelMain", modelmain_text))
    if bad_tokens:
        failures.append(f"unknown #-tokens: {bad_tokens}")
    counts, missing = lint_coverage(slice_text)
    if missing:
        failures.append(f"concrete names missing from Slice: {missing}")
    failures.extend(lint_worker_shapes(slice_text, specs))
    failures.extend(lint_defaults(entry_text, main_text, model_text, modelmain_text))
    failures.extend(lint_no_other_fetch(slice_text, entry_text))
    for label, text in (("Slice", slice_text), ("Entry", entry_text),
                        ("Main", main_text), ("Model", model_text),
                        ("ModelMain", modelmain_text)):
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

    print(f"arms simulated: {len(expected)}/{MAX_ARM + 1}, "
          f"concrete coverage: {lint_record['covered']}/{len(counts)}")
    if failures:
        print("FAILURES:")
        for f in failures:
            print(f"  - {f}")
        return 1
    print("scalar-model differential: all arms agree, all lints green")
    return 0


if __name__ == "__main__":
    sys.exit(main())
