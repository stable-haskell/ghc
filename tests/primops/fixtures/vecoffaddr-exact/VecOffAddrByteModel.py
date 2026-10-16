#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Static model-vs-fixture cross-check for the vec-offaddr byte-exact corpus.

STATUS: runnable NOW (pure stdlib Python, no GHC/java/nix/network). The
241-row corpus it models (VecOffAddrByteEntry, 30 shapes x 8 byte probes
plus the default arm) is wired-unproven: this driver pins every row's
expected byte so the post-capture native/JVM differential has an
independent oracle, and it lints the fixture for dispatch, geometry,
scaling, and primop-name errors without executing Haskell.

Two independent evaluation paths must agree on every probe:

* simulate(): a bytearray interpreter executing each worker's four
  transfers (ordinary read/write at index 1, As read/write at index 1,
  ordinary index/write at index 2, As index/write at index 2) with
  explicit span arithmetic (ordinary byteOffset = index*B, As
  byteOffset = index*S, in-bounds asserted) and the parsed probe
  offsets.
* closedform(): the documented per-probe formulas over the seeded
  source image (p0 = p2 = fill(2B-1), p1 = p3 = fill(S+B-1),
  p4 = fill(B-S), p5 = fill(B), p6 = p7 = 0).

Plus source lints over the fixture:

* every OffAddr#-token is one of the 180 concrete vector names or a
  scalar word8 helper (catches misspelled primop names without GHC);
* all 180 concrete vec-offaddr names appear (coverage) and each is in
  primops/implemented-names.txt;
* buffer sizes, init/zero bounds, and the eight probe offsets of every
  worker equal the B/S formulas parsed from the worker's own shape;
* entry arms are exactly 0..239 (arm 8k+p, seed k+11) plus the default
  probe, in VecCarrier.Kind declaration order, every worker used once.

Usage:
  python3 VecOffAddrByteModel.py --outroot /tmp/byteexact-out
Exit 0 when simulation == closed form on all 240 probes and every lint
passes; exit 1 otherwise. Emits expected-byte.out (241 oracle rows),
coverage.json, lint.json to OUTROOT.
"""

from __future__ import annotations

import argparse
import json
import re
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[3]  # <root>/tests/primops/fixtures/vecoffaddr-exact
BYTEENTRY = HERE / "VecOffAddrByteEntry.hs"
ENTRY = HERE.parent / "vecoffaddr" / "VecOffAddrEntry.hs"
NAMES = ROOT / "primops" / "implemented-names.txt"
KINDJAVA = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "VecCarrier.java"

# Pinned VecCarrier.Kind declaration order: (ghc_elem, lanes N, scalar bytes S).
SHAPES = [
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

KIND_TO_SHAPE = {
    "I8": ("Int8", 1), "I16": ("Int16", 2), "I32": ("Int32", 4),
    "I64": ("Int64", 8), "W8": ("Word8", 1), "W16": ("Word16", 2),
    "W32": ("Word32", 4), "W64": ("Word64", 8),
    "F32": ("Float", 4), "F64": ("Double", 8),
}

SCALAR_OFFADDR = {"readWord8OffAddr#", "writeWord8OffAddr#"}


def fail(msg: str, failures: list[str]) -> None:
    failures.append(msg)


def parse_corpus(text: str, label: str, failures: list[str]) -> dict[int, int] | None:
    m = re.search(r"sourceByte seed i = case remInt# i 64# of\n((?:  \d+# -> \d+#\n)+)  _ -> (.*)\n", text)
    if not m:
        fail(f"{label}: sourceByte block not found", failures)
        return None
    corpus: dict[int, int] = {}
    for key, val in re.findall(r"  (\d+)# -> (\d+)#\n", m.group(1)):
        corpus[int(key)] = int(val)
    if sorted(corpus) != list(range(56)):
        fail(f"{label}: corpus keys {sorted(corpus)[:8]}... != 0..55", failures)
    if any(not 0 <= v <= 255 for v in corpus.values()):
        fail(f"{label}: corpus value out of byte range", failures)
    if m.group(2) != "andI# (i *# 37# +# seed) 255#":
        fail(f"{label}: tail rule changed: {m.group(2)!r}", failures)
    return corpus


def fill_byte(corpus: dict[int, int], seed: int, i: int) -> int:
    r = i % 64
    if r < 56:
        return corpus[r]
    return (i * 37 + seed) & 0xFF


def parse_dispatch(text: str, failures: list[str]) -> list[tuple[int, str, int, int]]:
    m = re.search(r"^entry n = case n of\n(.*?)^  _ -> \(0# -# 1#\)$",
                  text, re.M | re.S)
    if not m:
        fail("entry dispatch block not found", failures)
        return []
    arms = []
    for arm, worker, seed, probe in re.findall(
            r"^  (\d+)# -> (byte\w+) (\d+)# (\d+)#$", m.group(1), re.M):
        arms.append((int(arm), worker, int(seed), int(probe)))
    if [a for a, _, _, _ in arms] != list(range(240)):
        got = [a for a, _, _, _ in arms]
        fail(f"arms not exactly 0..239 (got {len(got)}, min={min(got, default=None)} max={max(got, default=None)})",
             failures)
    return arms


def split_workers(text: str) -> dict[str, str]:
    starts = [(m.start(), m.group(1))
              for m in re.finditer(r"^byte([A-Z]\w*) :: Int# -> Int# -> Int#$", text, re.M)]
    workers = {}
    for i, (pos, name) in enumerate(starts):
        end = starts[i + 1][0] if i + 1 < len(starts) else len(text)
        workers["byte" + name] = text[pos:end]
    return workers


def shape_of(worker: str) -> tuple[str, int, int] | None:
    m = re.fullmatch(r"byte([A-Z][a-z0-9]*)X(\d+)", worker)
    if not m:
        return None
    for elem, lanes, s in SHAPES:
        if elem == m.group(1) and lanes == int(m.group(2)):
            return (elem, lanes, s)
    return None


def expected_names(elem: str, lanes: int) -> dict[str, int]:
    vec = f"{elem}X{lanes}"
    asc = f"{elem}OffAddrAs{vec}"
    return {
        f"read{vec}OffAddr#": 1, f"write{vec}OffAddr#": 2, f"index{vec}OffAddr#": 1,
        f"read{asc}#": 1, f"write{asc}#": 2, f"index{asc}#": 1,
    }


def check_worker(worker: str, body: str, failures: list[str]) -> dict | None:
    shape = shape_of(worker)
    if shape is None:
        fail(f"{worker}: name does not match a pinned shape", failures)
        return None
    elem, lanes, s = shape
    b = lanes * s
    sizes = [int(x) for x in re.findall(r"newPinnedByteArray# (\d+)#", body)]
    if sizes != [3 * b, 3 * b + 8]:
        fail(f"{worker}: buffer sizes {sizes} != [3B, 3B+8] = {[3 * b, 3 * b + 8]}", failures)
    mi = re.search(r"initialize src 0# (\d+)#", body)
    mz = re.search(r"zero dst 0# (\d+)#", body)
    if not mi or int(mi.group(1)) != 3 * b:
        fail(f"{worker}: initialize bound != 3B", failures)
    if not mz or int(mz.group(1)) != 3 * b + 8:
        fail(f"{worker}: zero bound != 3B+8", failures)
    offs = [int(x) for x in re.findall(r"readWord8OffAddr# dst (\d+)#", body)]
    want_offs = [2 * b - 1, s + b - 1, 3 * b - 1, 2 * s + b - 1, b, 2 * b, 0, 3 * b]
    if offs != want_offs:
        fail(f"{worker}: probe offsets {offs} != {want_offs}", failures)
    if body.count("readWord8OffAddr#") != 8:
        fail(f"{worker}: readWord8OffAddr# count {body.count('readWord8OffAddr#')} != 8", failures)
    got: dict[str, int] = {}
    for tok in re.findall(r"(?:read|write|index)[A-Za-z0-9]*OffAddr[A-Za-z0-9]*#", body):
        if tok in SCALAR_OFFADDR:
            continue
        got[tok] = got.get(tok, 0) + 1
    if got != expected_names(elem, lanes):
        fail(f"{worker}: vector primop multiset {sorted(got)} != expected 6 names", failures)
    unknown = [t for t in got if t not in expected_names(elem, lanes)]
    if unknown:
        fail(f"{worker}: unknown vector tokens {unknown}", failures)
    return {"shape": shape, "B": b, "S": s, "offsets": offs}


def simulate(corpus: dict[int, int], seed: int, b: int, s: int) -> list[int]:
    src = bytearray(fill_byte(corpus, seed, i) for i in range(3 * b))
    dst = bytearray(3 * b + 8)

    def move(sidx: int, sscale: int, didx: int, dscale: int) -> None:
        soff, doff = sidx * sscale, didx * dscale
        assert 0 <= soff and soff + b <= len(src), (soff, b, len(src))
        assert 0 <= doff and doff + b <= len(dst), (doff, b, len(dst))
        dst[doff:doff + b] = src[soff:soff + b]

    move(1, b, 1, b)          # ordinary read at 1, write at 1
    p0 = dst[2 * b - 1]
    move(1, s, 1, s)          # As read at 1, write at 1
    p1 = dst[s + b - 1]
    move(1, b, 2, b)          # ordinary index at 1 (== read, F-P1), write at 2
    p2 = dst[3 * b - 1]
    move(1, s, 2, s)          # As index at 1 (== read, F-P1), write at 2
    p3 = dst[2 * s + b - 1]
    return [p0, p1, p2, p3, dst[b], dst[2 * b], dst[0], dst[3 * b]]


def closedform(corpus: dict[int, int], seed: int, b: int, s: int) -> list[int]:
    f = lambda i: fill_byte(corpus, seed, i)
    return [f(2 * b - 1), f(s + b - 1), f(2 * b - 1), f(s + b - 1),
            f(b - s), f(b), 0, 0]


def kind_order() -> list[tuple[str, int, int]] | None:
    if not KINDJAVA.exists():
        return None
    text = KINDJAVA.read_text()
    m = re.search(r"enum Kind \{(.*?);", text, re.S)
    if not m:
        return None
    kinds = re.findall(r"^\s*([A-Z]\d+x\d+)\(", m.group(1), re.M)
    out = []
    for k in kinds:
        tag, lanes = k.split("x")
        if tag not in KIND_TO_SHAPE:
            return None
        elem, s = KIND_TO_SHAPE[tag]
        out.append((elem, int(lanes), s))
    return out


def main() -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("--outroot", required=True)
    args = ap.parse_args()
    outroot = Path(args.outroot)
    outroot.mkdir(parents=True, exist_ok=True)
    failures: list[str] = []

    if not BYTEENTRY.exists():
        print(f"missing {BYTEENTRY}", file=sys.stderr)
        return 2
    text = BYTEENTRY.read_text()
    corpus = parse_corpus(text, "ByteEntry", failures)
    if ENTRY.exists():
        entry_corpus = parse_corpus(ENTRY.read_text(), "Entry", failures)
        if corpus is not None and entry_corpus is not None and corpus != entry_corpus:
            fail("ByteEntry/Entry sourceByte corpora differ (shared-corpus claim)", failures)
    else:
        fail(f"sibling entry fixture missing: {ENTRY}", failures)

    arms = parse_dispatch(text, failures)
    workers = split_workers(text)
    if len(workers) != 30:
        fail(f"worker count {len(workers)} != 30", failures)

    kinds = kind_order()
    if kinds is None:
        print("note: VecCarrier.java Kind enum not parsed; order checked against pinned table only")
    elif kinds != SHAPES:
        fail("pinned SHAPES order != VecCarrier.Kind declaration order", failures)

    for k, (elem, lanes, s) in enumerate(SHAPES):
        worker = f"byte{elem}X{lanes}"
        if worker not in workers:
            fail(f"missing worker {worker}", failures)

    by_arm: dict[int, int] = {}
    if corpus is not None:
        for k, (elem, lanes, s) in enumerate(SHAPES):
            worker = f"byte{elem}X{lanes}"
            info = check_worker(worker, workers.get(worker, ""), failures)
            if info is None:
                continue
            seed = k + 11
            try:
                sim = simulate(corpus, seed, info["B"], info["S"])
            except AssertionError as e:
                fail(f"{worker}: span out of bounds: {e}", failures)
                continue
            closed = closedform(corpus, seed, info["B"], info["S"])
            if sim != closed:
                fail(f"{worker}: sim {sim} != closed {closed}", failures)
            for p in range(8):
                by_arm[8 * k + p] = sim[p]

        for arm, worker, seed, probe in arms:
            k, p = divmod(arm, 8)
            elem, lanes, _ = SHAPES[k]
            if worker != f"byte{elem}X{lanes}" or seed != k + 11 or probe != p:
                fail(f"arm {arm}: got {worker} {seed} {probe}, want byte{elem}X{lanes} {k + 11} {p}",
                     failures)

    # Coverage: union of per-worker names == 180 concrete names, all registered.
    cov: dict[str, int] = {}
    for elem, lanes, _ in SHAPES:
        for name in expected_names(elem, lanes):
            cov[name] = cov.get(name, 0) + 1
    missing_cov = [n for n in cov if text.count(n) == 0]
    if missing_cov:
        fail(f"names never referenced: {missing_cov[:6]}", failures)
    if NAMES.exists():
        registered = set(NAMES.read_text().split())
        unreg = sorted(set(cov) - registered)
        if unreg:
            fail(f"concrete names missing from implemented-names.txt: {unreg[:6]}", failures)
    else:
        fail(f"implemented-names.txt missing: {NAMES}", failures)

    rows = [f"{a} {by_arm[a]}" for a in range(240) if a in by_arm] + ["240 -1"]
    (outroot / "expected-byte.out").write_text("\n".join(rows) + "\n")
    (outroot / "coverage.json").write_text(json.dumps(
        {"concrete": len(cov), "referenced": len(cov) - len(missing_cov)}, indent=1) + "\n")
    (outroot / "lint.json").write_text(json.dumps({"failures": failures}, indent=1) + "\n")
    print(f"probes simulated: {len(by_arm)}/240, concrete coverage: {len(cov) - len(missing_cov)}/180")
    if failures:
        print("FAILURES:")
        for msg in failures:
            print(f"  - {msg}")
        return 1
    print("byte-model OK: simulate == closed form on 240 probes, all lints green")
    return 0


if __name__ == "__main__":
    sys.exit(main())
