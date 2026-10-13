#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""word-qual phase 1: verify frozen bound-input corpora.

Three-way consistency (order-sensitive, mod 2^64) between:
  1. this directory's corpus files (the frozen qualification bound),
  2. the EXISTING check drivers' hardcoded INPUTS/PAIRS (parsed from .java),
  3. the EXISTING native mains' `inputs`/`pairs` (parsed from .hs).

Check/HS sources are parsed, never duplicated, so this verifier fails
loudly if any side drifts. No GHC, no JVM, no network required.

Usage:  python3 tests/primops/fixtures/word-qual/verify_corpora.py
Exit 0 with `ok` lines, else AssertionError naming the mismatch.
"""
import pathlib
import re
import sys

M64 = (1 << 64) - 1
HERE = pathlib.Path(__file__).resolve().parent
ROOT = HERE.parents[3]
CHECKS = ROOT / "jvm/compiler/test/ghcjvm/compiler"
FIX = ROOT / "tests/primops/fixtures"


def to_u64(tok):
    tok = tok.strip().rstrip("Ll")
    if tok == "Long.MAX_VALUE":
        return (1 << 63) - 1
    if tok == "Long.MIN_VALUE":
        return 1 << 63
    v = int(tok, 16) if tok.lower().startswith(("0x", "-0x")) else int(tok)
    return v & M64


def java_inputs(name):
    src = (CHECKS / f"{name}.java").read_text()
    m = re.search(r"long\[\] INPUTS = \{(.*?)\};", src, re.S)
    assert m, f"{name}: INPUTS not found"
    body = re.sub(r"//.*", "", m.group(1))
    return [to_u64(t) for t in body.split(",") if t.strip()]


def java_pairs(name):
    src = (CHECKS / f"{name}.java").read_text()
    m = re.search(r"long\[\]\[\] PAIRS = \{(.*?)\n  \};", src, re.S)
    assert m, f"{name}: PAIRS not found"
    body = re.sub(r"//.*", "", m.group(1))
    out = []
    for pm in re.finditer(r"\{([^}]*)\}", body):
        a, b = pm.group(1).split(",")
        out.append((to_u64(a), to_u64(b)))
    return out


def java_names(name, array):
    src = (CHECKS / f"{name}.java").read_text()
    m = re.search(rf"String\[\] {array} = \{{(.*?)\}};", src, re.S)
    assert m, f"{name}: {array} not found"
    return re.findall(r'"([^"]+)"', m.group(1))


NUM = r"-?(?:0[xX][0-9A-Fa-f]+|\d+)"


def hs_list(path, binding):
    """Parse a plain `binding = [ ... ]` literal list from a NativeMain."""
    src = (FIX / path).read_text()
    m = re.search(rf"^{binding} =\n(.*?)\n  \]\n", src, re.S | re.M)
    assert m, f"{path}: `{binding} = [...]` not found"
    return [to_u64(t) for t in re.findall(NUM, m.group(1))]


def hs_pairs(path):
    src = (FIX / path).read_text()
    m = re.search(r"^pairs =\n(.*?)\n  \]\n", src, re.S | re.M)
    assert m, f"{path}: `pairs = [...]` not found"
    pat = rf"\(({NUM}), ({NUM})\)"
    return [(to_u64(a), to_u64(b))
            for a, b in re.findall(pat, m.group(1))]


def corpus_values(path):
    vals, raw = [], []
    for line in (HERE / path).read_text().splitlines():
        line = line.strip()
        if not line or line.startswith("#") or line.startswith("["):
            continue
        raw.append(line)
        vals.append(to_u64(line))
    return vals, raw


def corpus_pairs(path, section=None):
    out, raw, cur = [], [], None
    for line in (HERE / path).read_text().splitlines():
        line = line.strip()
        if not line or line.startswith("#"):
            continue
        if line.startswith("["):
            cur = line.strip("[]")
            continue
        if section is not None and cur != section:
            continue
        raw.append(line)
        a, b = line.split()
        out.append((to_u64(a), to_u64(b)))
    return out, raw


def check(cond, detail):
    if not cond:
        raise AssertionError(detail)


def main():
    # --- unary word (int-lane, signed print) ---
    cw, raw = corpus_values("unary-word-inputs.txt")
    check(all(re.fullmatch(r"-?\d+", r) for r in raw), "unary-word: non-decimal line")
    check(all(-(1 << 63) <= int(r) < (1 << 63) for r in raw), "unary-word: out of int64")
    jw = java_inputs("WordBitOpsCheck")
    hw = hs_list("WordBitSliceNativeMain.hs", "inputs")
    check(cw == jw, f"unary-word != WordBitOpsCheck INPUTS ({len(cw)} vs {len(jw)})")
    check(cw == hw, "unary-word != WordBitSliceNativeMain inputs")
    for must in (0, 1, M64):
        check(must in cw, f"unary-word: missing edge {must:#x}")
    print(f"ok unary-word-inputs.txt: {len(cw)} values, check+hs agree")

    # --- unary narrow (shared by clz/ctz + bitrev checks) ---
    cn, raw = corpus_values("unary-narrow-inputs.txt")
    check(all(re.fullmatch(r"-?\d+", r) for r in raw), "unary-narrow: non-decimal line")
    jn = java_inputs("WordBitNarrowCheck")
    jr = java_inputs("WordBitReverseCheck")
    check(jn == jr, "WordBitNarrowCheck INPUTS != WordBitReverseCheck INPUTS")
    check(cn == jn, "unary-narrow != narrow/reverse check INPUTS")
    check(cn == hs_list("WordBitNarrowSliceNativeMain.hs", "inputs"), "unary-narrow != narrow hs")
    check(cn == hs_list("WordBitReverseSliceNativeMain.hs", "inputs"), "unary-narrow != reverse hs")
    for must in (0, 1, 2, 3, 255, 256, 65535, 65536, (1 << 32) - 1, 1 << 32,
                 (1 << 64) - 1, 1 << 63):
        check(must & M64 in cn, f"unary-narrow: missing edge {must:#x}")
    print(f"ok unary-narrow-inputs.txt: {len(cn)} values, 2 checks+2 hs agree")

    # --- unary word64 (unsigned print) ---
    c64, raw = corpus_values("unary-word64-inputs.txt")
    check(all(re.fullmatch(r"\d+", r) for r in raw), "unary-word64: non-unsigned line")
    check(all(int(r) <= M64 for r in raw), "unary-word64: out of range")
    j64 = java_inputs("Word64BitOpsCheck")
    check(c64 == j64, "unary-word64 != Word64BitOpsCheck INPUTS")
    check(c64 == hs_list("Word64SliceNativeMain.hs", "inputs"), "unary-word64 != hs inputs")
    for must in (0, 1, M64, 1 << 63):
        check(must in c64, f"unary-word64: missing edge {must:#x}")
    print(f"ok unary-word64-inputs.txt: {len(c64)} values, check+hs agree")

    # --- wide pdep pairs (shared by PdepPextCheck + Word64BitOpsCheck) ---
    cp, raw = corpus_pairs("pairs-pdep-inputs.txt")
    check(all(re.fullmatch(r"\d+ \d+", r) for r in raw), "pairs-pdep: bad line")
    jp = java_pairs("PdepPextCheck")
    jw64 = java_pairs("Word64BitOpsCheck")
    check(jp == jw64, "PdepPextCheck PAIRS != Word64BitOpsCheck PAIRS")
    check(cp == jp, "pairs-pdep != check PAIRS")
    check(cp == hs_pairs("PdepPextSliceNativeMain.hs"), "pairs-pdep != pdep hs")
    check(cp == hs_pairs("Word64SliceNativeMain.hs"), "pairs-pdep != w64 hs")
    seen = {v for p in cp for v in p}
    for must in (0, 1, M64, 1 << 63, 0x5555555555555555, 0xAAAAAAAAAAAAAAAA,
                 0x0123456789ABCDEF, 0xFEDCBA9876543210, 42):
        check(must in seen, f"pairs-pdep: missing edge {must:#x}")
    check((1 << 63, 1 << 63) in cp, "pairs-pdep: missing sign-bit pair")
    print(f"ok pairs-pdep-inputs.txt: {len(cp)} pairs, 2 checks+2 hs agree")

    # --- narrow pdep pairs: edges + seeded randoms ---
    ce, _ = corpus_pairs("pairs-narrow-pdep-inputs.txt", "edges")
    cr, raw = corpus_pairs("pairs-narrow-pdep-inputs.txt", "randoms")
    check(all(re.fullmatch(r"\d+ \d+", r) for r in raw), "narrow randoms: bad line")
    jne = java_pairs("NarrowPdepPextCheck")
    check(ce == jne, "narrow edges != NarrowPdepPextCheck PAIRS")
    hs_src = (FIX / "NarrowPdepPextSliceNativeMain.hs").read_text()
    check("concatMap boundary [8, 16, 32]" in hs_src, "hs: boundary generator changed")
    check("bit (w - 1)" in hs_src and "bit w" in hs_src, "hs: boundary shape changed")
    check("pairs = edges ++ randoms" in hs_src, "hs: pairs composition changed")
    lit = [(to_u64(a), to_u64(b))
           for a, b in re.findall(rf"\(({NUM}), ({NUM})\)", hs_src)]
    check(all(p in jne for p in lit), "hs literal pair missing from check PAIRS")
    eseen = {v for p in ce for v in p}
    for must in (0x80, 0x100, 0x8000, 0x10000, 0x80000000, 0x100000000):
        check(must in eseen, f"narrow edges: missing boundary {must:#x}")
    m = re.search(r"take (\d+) \(pairUp \(iterate xorshift (0x[0-9A-Fa-f]+)\)\)", hs_src)
    check(m, "hs: randoms generator shape changed")
    want_n, seed = int(m.group(1)), int(m.group(2), 16)

    def xorshift(x):
        a = (x ^ ((x << 13) & M64)) & M64
        b = (a ^ (a >> 7)) & M64
        return (b ^ ((b << 17) & M64)) & M64

    stream, x = [], seed
    for _ in range(2 * want_n + 1):
        stream.append(x)
        x = xorshift(x)
    expect = [(stream[i], stream[i + 1]) for i in range(0, 2 * want_n, 2)]
    check(cr == expect, "narrow randoms != xorshift64(seed) from hs")
    print(f"ok pairs-narrow-pdep-inputs.txt: {len(ce)} edges + {len(cr)} randoms"
          f" (seed {seed:#x}), check+hs agree")

    # --- corpus line-count contracts (phase-2 capture sizes) ---
    n = lambda c, a="NAMES": len(java_names(c, a))
    contracts = {
        "WordBitOpsCheck --native-corpus": (n("WordBitOpsCheck"), len(cw)),
        "WordBitNarrowCheck --native-corpus": (n("WordBitNarrowCheck"), len(cn)),
        "WordBitReverseCheck --native-corpus": (n("WordBitReverseCheck"), len(cn)),
        "PdepPextCheck --native-corpus": (n("PdepPextCheck"), len(cp)),
        "Word64BitOpsCheck --native-corpus":
            (None, len(java_names("Word64BitOpsCheck", "UNAMES")) * len(c64)
             + len(java_names("Word64BitOpsCheck", "BNAMES")) * len(cp)),
        "NarrowPdepPext native (per O-level)":
            (n("NarrowPdepPextCheck"), len(ce) + len(cr)),
    }
    for label, (ops, per) in contracts.items():
        total = per if ops is None else ops * per
        print(f"ok {label}: {total} lines"
              + (f" ({ops} ops x {per})" if ops is not None else ""))
    check(contracts["WordBitOpsCheck --native-corpus"] == (10, 20), "wordbit shape drift")
    check(contracts["WordBitNarrowCheck --native-corpus"] == (6, 24), "narrow shape drift")
    check(contracts["WordBitReverseCheck --native-corpus"] == (3, 24), "reverse shape drift")
    check(contracts["PdepPextCheck --native-corpus"] == (2, 33), "pdep shape drift")
    print("word-qual corpora: ALL OK")


if __name__ == "__main__":
    try:
        main()
    except AssertionError as e:
        print(f"FAIL: {e}", file=sys.stderr)
        sys.exit(1)
