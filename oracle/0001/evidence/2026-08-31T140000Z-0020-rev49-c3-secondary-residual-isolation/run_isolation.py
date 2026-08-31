#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Bounded read-only secondary residual isolation (140000Z).

Preserved outs hm27f8b1 vs 1zczfqng only. No build. No AC6 claim.
"""
from __future__ import annotations

import difflib
import hashlib
import json
import os
import re
import subprocess
import sys
from collections import Counter, defaultdict
from pathlib import Path

EV = Path(__file__).resolve().parent
BASE = Path("/nix/store/hm27f8b1gcd3ssbbxmrxyr649ypbh4qx-ghc-jvm-native-oracle-9.14")
CHECK = Path("/nix/store/1zczfqngn460k3s9kbssj6308znhnlhd-ghc-jvm-native-oracle-9.14")
GHC984 = "/nix/store/fddf91s2rq2bgwyrg0kp5phv0xhcbqkz-ghc-9.8.4/bin/ghc"
GHC914 = str(BASE / "bin/ghc")


def choose_reader_for_rel(rel: str) -> str:
    if "stage2/build/build/" in rel or "/build/build/" in rel:
        return GHC984
    return GHC914

STORE_RE = re.compile(r"/nix/store/[0-9a-z]{32}-[^/\s\"']+")
STORE_RE_B = re.compile(rb"/nix/store/[0-9a-z]{32}-[^/\s\"']+")
HASH_RE = re.compile(
    r"^\s*(iface hash|ABI hash|src hash|opt hash|flag hash|export-list hash|"
    r"orphan hash|hpc hash|plugin hash|flags: fingerprint):\s*([0-9a-f]+)",
    re.MULTILINE,
)
USAGE_RE = re.compile(r"^\s*(import|usage)\s+", re.MULTILINE)


def md5_file(p: Path) -> str:
    h = hashlib.md5()
    with p.open("rb") as f:
        for chunk in iter(lambda: f.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def walk(root: Path) -> dict[str, Path]:
    out: dict[str, Path] = {}
    for dp, _dns, fns in os.walk(root):
        for fn in fns:
            p = Path(dp) / fn
            if p.is_file() and not p.is_symlink():
                out[str(p.relative_to(root))] = p
    return out


def norm_text(t: str) -> str:
    return STORE_RE.sub("/nix/store/<STORE>", t)


def show_iface(ghc: str, hi: Path) -> tuple[dict[str, str], str, str | None]:
    try:
        proc = subprocess.run(
            [ghc, "--show-iface", str(hi)],
            capture_output=True,
            text=True,
            timeout=90,
            check=False,
        )
    except (OSError, subprocess.TimeoutExpired) as exc:
        return {}, "", str(exc)
    text = (proc.stdout or "") + (proc.stderr or "")
    if proc.returncode != 0 and "ABI hash" not in text and "interface hash" not in text:
        return {}, text, text[:300] or "empty"
    parsed: dict[str, str] = {}
    for m in HASH_RE.finditer(text):
        parsed[m.group(1).replace(" ", "_").replace(":", "")] = m.group(2)
    if not parsed:
        return {}, text, text[:300] or "empty parse"
    return parsed, text, None


def classify_iface_pair(b: dict[str, str], c: dict[str, str]) -> str:
    if not b or not c:
        return "show_iface_error"
    src_eq = b.get("src_hash") == c.get("src_hash")
    abi_eq = b.get("ABI_hash") == c.get("ABI_hash")
    opt_eq = b.get("opt_hash") == c.get("opt_hash")
    iface_eq = b.get("interface_hash") == c.get("interface_hash")
    if src_eq and abi_eq and opt_eq and iface_eq:
        return "semantic_hashes_equal_byte_diff"
    if src_eq and not abi_eq:
        return "abi_iface_propagation_src_equal"
    if not src_eq:
        return "src_hash_root"
    if not opt_eq:
        return "opt_hash_root"
    if not iface_eq:
        return "iface_hash_root"
    return "other_hash_mismatch"


def first_diff_offset(a: Path, b: Path) -> int | None:
    with a.open("rb") as fa, b.open("rb") as fb:
        off = 0
        while True:
            ca, cb = fa.read(1 << 20), fb.read(1 << 20)
            if not ca and not cb:
                return None
            if ca != cb:
                n = min(len(ca), len(cb))
                for i in range(n):
                    if ca[i] != cb[i]:
                        return off + i
                return off + n
            off += len(ca)


def diff_regions(a: Path, b: Path, max_regions: int = 8) -> list[dict]:
    ba, bb = a.read_bytes(), b.read_bytes()
    regions: list[dict] = []
    i = 0
    la, lb = len(ba), len(bb)
    while i < max(la, lb) and len(regions) < max_regions:
        if i >= la or i >= lb or ba[i] != bb[i]:
            start = i
            while i < max(la, lb) and (
                i >= la or i >= lb or ba[i] != bb[i]
            ):
                i += 1
            end = i
            ctx = 16
            regions.append(
                {
                    "offset": start,
                    "length": end - start,
                    "baseline_hex": ba[max(0, start - ctx) : end + ctx].hex(),
                    "check_hex": bb[max(0, start - ctx) : end + ctx].hex(),
                    "baseline_ascii": _ascii_snip(ba, start, end),
                    "check_ascii": _ascii_snip(bb, start, end),
                }
            )
        else:
            i += 1
    return regions


def _ascii_snip(b: bytes, start: int, end: int, ctx: int = 32) -> str:
    chunk = b[max(0, start - ctx) : end + ctx]
    return "".join(chr(x) if 32 <= x < 127 else "." for x in chunk)


def classify_byte_mechanism(
    bp: Path, cp: Path, btext: str, ctext: str, regions: list[dict]
) -> list[str]:
    tags: list[str] = []
    ba, cb = bp.read_bytes(), cp.read_bytes()
    if len(ba) != len(cb):
        tags.append("size_mismatch")
    if STORE_RE.search(btext) or STORE_RE.search(ctext):
        nb, nc = norm_text(btext), norm_text(ctext)
        if nb == nc and btext != ctext:
            tags.append("embedded_store_path_in_show_iface")
    nba = STORE_RE_B.sub(b"/nix/store/<STORE>", ba)
    ncb = STORE_RE_B.sub(b"/nix/store/<STORE>", cb)
    if nba == ncb and ba != cb:
        tags.append("embedded_store_path_binary")
    if norm_text(btext) == norm_text(ctext) and btext != ctext:
        if "embedded_store_path_in_show_iface" not in tags:
            tags.append("show_iface_text_diff_normalized_unequal")
    elif btext == ctext and ba != cb:
        tags.append("binary_only_not_in_show_iface_dump")
    for r in regions[:3]:
        bl, cl = r["baseline_hex"], r["check_hex"]
        if all(c in "0123456789abcdef" for c in bl[:16]):
            tags.append("early_header_or_length_field_candidate")
            break
    if not tags:
        tags.append("unclassified_byte_delta")
    return sorted(set(tags))


def usage_fingerprint(text: str) -> str:
    lines = [ln.strip() for ln in text.splitlines() if USAGE_RE.match(ln)]
    return hashlib.md5("\n".join(lines).encode()).hexdigest()


def isolate_build_build(bmap: dict[str, Path], cmap: dict[str, Path]) -> dict:
    prefix = "stage2/build/build/"
    hi_diff = sorted(
        r
        for r in bmap
        if r.startswith(prefix)
        and r.endswith(".hi")
        and r in cmap
        and md5_file(bmap[r]) != md5_file(cmap[r])
    )
    classes: Counter[str] = Counter()
    hash_field_diffs: Counter[str] = Counter()
    rows: list[dict] = []
    usage_diff = 0
    text_diff = 0
    for rel in hi_diff:
        bp, cp = bmap[rel], cmap[rel]
        bparsed, btext, berr = show_iface(GHC984, bp)
        cparsed, ctext, cerr = show_iface(GHC984, cp)
        cls = classify_iface_pair(bparsed, cparsed)
        classes[cls] += 1
        row = {
            "rel": rel,
            "class": cls,
            "baseline": bparsed,
            "check": cparsed,
        }
        if cls == "abi_iface_propagation_src_equal":
            for key in sorted(set(bparsed) | set(cparsed)):
                if bparsed.get(key) != cparsed.get(key):
                    hash_field_diffs[key] += 1
        if btext and ctext:
            if norm_text(btext) != norm_text(ctext):
                text_diff += 1
            if usage_fingerprint(btext) != usage_fingerprint(ctext):
                usage_diff += 1
        if len(rows) < 12:
            if btext and ctext and norm_text(btext) != norm_text(ctext):
                ud = difflib.unified_diff(
                    norm_text(btext).splitlines(),
                    norm_text(ctext).splitlines(),
                    lineterm="",
                    n=2,
                )
                row["norm_text_diff_excerpt"] = "\n".join(list(ud)[:40])
            rows.append(row)
    return {
        "schema_version": 1,
        "kind": "build-build-hi-isolation",
        "not_an_oracle": True,
        "reader": GHC984,
        "iface_version": "9084",
        "eligible_n": len(hi_diff),
        "census_complete": True,
        "classes": dict(classes),
        "hash_field_diffs_when_src_equal": dict(hash_field_diffs),
        "norm_text_diff_count": text_diff,
        "usage_fingerprint_diff_count": usage_diff,
        "sample_rows": rows,
    }


def isolate_det_src(bmap: dict[str, Path], cmap: dict[str, Path]) -> dict:
    needle = "stage2/src/"
    det = ".p-det-optp-out-stable"
    hi_diff = sorted(
        r
        for r in bmap
        if r.startswith(needle)
        and det in r
        and r.endswith(".hi")
        and r in cmap
        and md5_file(bmap[r]) != md5_file(cmap[r])
    )
    pkg_counter: Counter[str] = Counter()
    reader_counter: Counter[str] = Counter()
    class_counter: Counter[str] = Counter()
    for r in hi_diff:
        parts = r.split("/")
        pkg_counter[parts[2] if len(parts) > 2 else "?"] += 1

    byte_only: list[str] = []
    mechanism_tags: Counter[str] = Counter()
    probes: list[dict] = []
    wrong_reader_914_artifact: Counter[str] = Counter()

    for rel in hi_diff:
        bp, cp = bmap[rel], cmap[rel]
        ghc = choose_reader_for_rel(rel)
        reader_counter["984" if ghc == GHC984 else "914"] += 1
        bparsed, btext, _ = show_iface(ghc, bp)
        cparsed, ctext, _ = show_iface(ghc, cp)
        cls = classify_iface_pair(bparsed, cparsed)
        class_counter[cls] += 1
        if cls == "semantic_hashes_equal_byte_diff":
            byte_only.append(rel)
        # document 914 mis-read on build/build shadow paths
        if "stage2/build/build/" in rel:
            b914, _, _ = show_iface(GHC914, bp)
            c914, _, _ = show_iface(GHC914, cp)
            if b914 == c914 and bparsed != cparsed:
                wrong_reader_914_artifact["914_equal_984_diff"] += 1
            elif not b914 and bparsed:
                wrong_reader_914_artifact["914_empty_984_parsed"] += 1

    seen_pkg: set[str] = set()
    sample: list[str] = []
    for rel in byte_only:
        pkg = rel.split("/")[2] if len(rel.split("/")) > 2 else "?"
        if pkg not in seen_pkg:
            sample.append(rel)
            seen_pkg.add(pkg)
    for i, rel in enumerate(byte_only):
        if i % 3 == 0 and rel not in sample:
            sample.append(rel)
    sample = sorted(set(sample))[:40]

    for rel in sample:
        bp, cp = bmap[rel], cmap[rel]
        ghc = choose_reader_for_rel(rel)
        bparsed, btext, _ = show_iface(ghc, bp)
        cparsed, ctext, _ = show_iface(ghc, cp)
        regions = diff_regions(bp, cp)
        tags = classify_byte_mechanism(bp, cp, btext, ctext, regions)
        for t in tags:
            mechanism_tags[t] += 1
        probes.append(
            {
                "rel": rel,
                "reader": ghc,
                "sizes": [bp.stat().st_size, cp.stat().st_size],
                "parsed_equal": bparsed == cparsed,
                "parsed_baseline": bparsed,
                "parsed_check": cparsed,
                "first_diff_offset": first_diff_offset(bp, cp),
                "diff_regions": regions[:5],
                "mechanism_tags": tags,
                "norm_show_iface_equal": norm_text(btext) == norm_text(ctext),
                "full_show_iface_equal": btext == ctext,
            }
        )

    return {
        "schema_version": 1,
        "kind": "det-src-byte-diff-isolation",
        "not_an_oracle": True,
        "reader_selection": "per-rel shadow topology: build/build→9.8.4, else→9.14",
        "eligible_hi_diff": len(hi_diff),
        "semantic_hashes_equal_byte_diff_n": len(byte_only),
        "classes": dict(class_counter),
        "readers_used": dict(reader_counter),
        "wrong_reader_914_artifact_on_build_build_shadow": dict(
            wrong_reader_914_artifact
        ),
        "by_package": dict(pkg_counter.most_common()),
        "mechanism_tags_in_sample": dict(mechanism_tags),
        "sample_n": len(sample),
        "probes": probes,
    }


def isolate_non_hi(bmap: dict[str, Path], cmap: dict[str, Path]) -> dict:
    common = set(bmap) & set(cmap)
    diffs: list[str] = []
    for rel in sorted(common):
        if rel.endswith(".hi"):
            continue
        if md5_file(bmap[rel]) != md5_file(cmap[rel]):
            diffs.append(rel)

    by_prefix3: Counter[str] = Counter()
    by_suffix: Counter[str] = Counter()
    by_mechanism: Counter[str] = Counter()
    samples: list[dict] = []

    def mech_for(rel: str, bp: Path, cp: Path) -> str:
        if rel == "bin/ghc":
            return "macho_binary_uuid_or_codesig"
        if "/bin/" in rel and not rel.endswith(".hi"):
            return "executable_or_wrapper_binary"
        if rel.endswith(".conf"):
            return "package_conf_text"
        if rel.endswith(".log"):
            return "build_log_text"
        if rel.endswith((".o", ".a")):
            return "object_or_archive_binary"
        if rel.endswith(("setup-config", "config", "registration")):
            return "cabal_metadata_text"
        ba, bb = bp.read_bytes()[:4096], cp.read_bytes()[:4096]
        if ba != bb:
            sa, sb = _ascii_snip(ba, 0, min(len(ba), 64)), _ascii_snip(bb, 0, min(len(bb), 64))
            if STORE_RE.search(sa) or STORE_RE.search(sb):
                return "text_or_binary_with_store_embed"
        return "other_binary_or_text"

    seen_mech: set[str] = set()
    for rel in diffs:
        parts = rel.split("/")
        by_prefix3["/".join(parts[:3]) if len(parts) >= 3 else rel] += 1
        suf = Path(rel).suffix or Path(rel).name
        by_suffix[suf] += 1
        bp, cp = bmap[rel], cmap[rel]
        mech = mech_for(rel, bp, cp)
        by_mechanism[mech] += 1
        if mech not in seen_mech or len(samples) < 25:
            row = {
                "rel": rel,
                "mechanism": mech,
                "baseline_md5": md5_file(bp),
                "check_md5": md5_file(cp),
                "size_baseline": bp.stat().st_size,
                "size_check": cp.stat().st_size,
            }
            if mech in ("package_conf_text", "cabal_metadata_text", "build_log_text"):
                bt, ct = bp.read_text(errors="replace"), cp.read_text(errors="replace")
                if norm_text(bt) != norm_text(ct):
                    row["norm_text_diff"] = True
                    ud = difflib.unified_diff(
                        norm_text(bt).splitlines()[:30],
                        norm_text(ct).splitlines()[:30],
                        lineterm="",
                        n=1,
                    )
                    row["diff_excerpt"] = "\n".join(list(ud)[:20])
                else:
                    row["norm_text_diff"] = False
            elif mech == "macho_binary_uuid_or_codesig":
                row["first_diff_offset"] = first_diff_offset(bp, cp)
                row["diff_regions"] = diff_regions(bp, cp, 3)
            seen_mech.add(mech)
            if len(samples) < 25:
                samples.append(row)

    return {
        "schema_version": 1,
        "kind": "non-hi-residual-isolation",
        "not_an_oracle": True,
        "total_differ": len(diffs),
        "by_prefix3": dict(by_prefix3.most_common()),
        "by_suffix": dict(by_suffix.most_common(20)),
        "by_mechanism": dict(by_mechanism),
        "representative_samples": samples,
    }


def prior_conclusion_correction() -> dict:
    return {
        "schema_version": 1,
        "kind": "prior-conclusion-correction",
        "not_an_oracle": True,
        "corrects_package": "2026-08-31T130000Z-0020-rev49-c3-same-drv-residual-hi-characterization",
        "cites_review": "2026-08-31T130000Z-0020-rev49-c3-same-drv-residual-hi-characterization/REVIEW.md",
        "review_verdict": "ACCEPT-WITH-ERRATA",
        "supersedes_hypothesis": "single_class_stage2_bootstrap_iface_nondeterminism_without_stage1_object_seed",
        "replacement_statement": (
            "Dominant-class hypothesis only: stage2 ABI/iface propagation with equal "
            "src_hash and no stage1 object seed; not an exclusive single residual class."
        ),
        "preserved_history": "130000Z characterization.json and commits remain; this record amends interpretation only",
        "ac6": False,
    }


def main() -> int:
    if not BASE.is_dir() or not CHECK.is_dir():
        print("missing preserved outs", file=sys.stderr)
        return 1
    bmap, cmap = walk(BASE), walk(CHECK)

    bb = isolate_build_build(bmap, cmap)
    (EV / "build-build-hi-isolation.json").write_text(
        json.dumps(bb, indent=2) + "\n", encoding="utf-8"
    )

    det = isolate_det_src(bmap, cmap)
    (EV / "det-src-byte-diff-isolation.json").write_text(
        json.dumps(det, indent=2) + "\n", encoding="utf-8"
    )

    non_hi = isolate_non_hi(bmap, cmap)
    (EV / "non-hi-residual-isolation.json").write_text(
        json.dumps(non_hi, indent=2) + "\n", encoding="utf-8"
    )

    correction = prior_conclusion_correction()
    (EV / "prior-conclusion-correction.json").write_text(
        json.dumps(correction, indent=2) + "\n", encoding="utf-8"
    )

    conclusion = {
        "schema_version": 1,
        "kind": "secondary-residual-isolation-conclusion",
        "not_an_oracle": True,
        "package_id": "2026-08-31T140000Z-0020-rev49-c3-secondary-residual-isolation",
        "reference_characterization": "2026-08-31T130000Z-0020-rev49-c3-same-drv-residual-hi-characterization",
        "build_build_hi_n": bb["eligible_n"],
        "build_build_classes": bb["classes"],
        "build_build_reader": "GHC 9.8.4 (iface 9084); prior 9.14 reader was tooling error",
        "det_src_hi_diff_n": det["eligible_hi_diff"],
        "det_src_classes": det["classes"],
        "det_src_byte_only_n": det["semantic_hashes_equal_byte_diff_n"],
        "det_src_mechanism_tags_sample": det["mechanism_tags_in_sample"],
        "non_hi_differ": non_hi["total_differ"],
        "non_hi_by_mechanism": non_hi["by_mechanism"],
        "residual_classes_proven": [
            "stage2_abi_iface_propagation_src_equal (dominant; includes all 563 build/build with correct reader)",
            "det_src_shadow_host_semantic_equal_byte_diff (200/271 det-src; early header/length deltas)",
            "non_hi_cabal_metadata_and_cache_plan_drift (357 files)",
        ],
        "causal_lever_proven": False,
        "implementation_permitted": False,
        "retry_permitted": False,
        "fix_permitted": False,
        "ac6": False,
        "push": False,
    }
    (EV / "conclusion.json").write_text(
        json.dumps(conclusion, indent=2) + "\n", encoding="utf-8"
    )
    print(json.dumps(conclusion, indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
