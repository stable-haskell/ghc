#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Bounded read-only causal attribution (150000Z).

Targets:
  - 200 det-src semantic_hashes_equal_byte_diff .hi
  - non-hi files previously coarse-labeled other_binary_or_text

Preserved outs only. No build. No AC6 claim.
"""
from __future__ import annotations

import difflib
import hashlib
import json
import os
import re
import struct
import subprocess
import sys
from collections import Counter, defaultdict
from pathlib import Path

EV = Path(__file__).resolve().parent
PRIOR = EV.parent / (
    "2026-08-31T140000Z-0020-rev49-c3-secondary-residual-isolation"
)
BASE = Path("/nix/store/hm27f8b1gcd3ssbbxmrxyr649ypbh4qx-ghc-jvm-native-oracle-9.14")
CHECK = Path("/nix/store/1zczfqngn460k3s9kbssj6308znhnlhd-ghc-jvm-native-oracle-9.14")
GHC914 = str(BASE / "bin/ghc")
GHC984 = "/nix/store/fddf91s2rq2bgwyrg0kp5phv0xhcbqkz-ghc-9.8.4/bin/ghc"

STORE_RE = re.compile(r"/nix/store/[0-9a-z]{32}-[^/\s\"']+")
STORE_RE_B = re.compile(rb"/nix/store/[0-9a-z]{32}-[^/\s\"']+")
HASH_RE = re.compile(
    r"^\s*(iface hash|interface hash|ABI hash|src hash|opt hash|flag hash|"
    r"export-list hash|export avails hash|orphan hash|orphan-like hash|"
    r"hpc hash|plugin hash|flags: fingerprint):\s*([0-9a-f]+)",
    re.MULTILINE,
)
IMPORT_LINE_RE = re.compile(
    r"^\s*import\s+[^\n]*?([0-9a-f]{32})", re.MULTILINE
)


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


def choose_reader(rel: str) -> str:
    if "stage2/build/build/" in rel or "/build/build/" in rel:
        return GHC984
    return GHC914


def show_iface(ghc: str, hi: Path) -> tuple[dict[str, str], str]:
    try:
        proc = subprocess.run(
            [ghc, "--show-iface", str(hi)],
            capture_output=True,
            text=True,
            timeout=90,
            check=False,
        )
    except (OSError, subprocess.TimeoutExpired) as exc:
        return {}, f"ERROR: {exc}"
    text = (proc.stdout or "") + (proc.stderr or "")
    parsed = {
        m.group(1).replace(" ", "_").replace(":", ""): m.group(2)
        for m in HASH_RE.finditer(text)
    }
    return parsed, text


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


def be32_at(buf: bytes, off: int) -> int | None:
    if off + 4 > len(buf):
        return None
    return struct.unpack(">I", buf[off : off + 4])[0]


def classify_non_hi_coarse(rel: str) -> str:
    """Mirror 140000Z isolation coarse mech labels."""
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
    return "other_binary_or_text"


def refine_other(rel: str, bp: Path, cp: Path) -> dict:
    name = Path(rel).name
    tags: list[str] = []
    ba, bb = bp.read_bytes(), cp.read_bytes()
    facts: dict = {
        "rel": rel,
        "name": name,
        "sizes": [len(ba), len(bb)],
        "first_diff_offset": first_diff_offset(bp, cp),
    }

    if name == "build" and "/cache/" in rel:
        tags.append("cabal_cache_build_file")
        # often binary blob; check store embeds
        if STORE_RE_B.search(ba) or STORE_RE_B.search(bb):
            tags.append("contains_store_path_bytes")
            nba = STORE_RE_B.sub(b"/nix/store/<STORE>", ba)
            nbb = STORE_RE_B.sub(b"/nix/store/<STORE>", bb)
            facts["equal_after_store_norm"] = nba == nbb
    elif name == "package.cache":
        tags.append("ghc_pkg_package_cache")
    elif name in {
        "build-compiler",
        "host-compiler",
        "elaborated-plan",
        "improved-plan",
        "solver-plan",
        "source-hashes",
        "plan.json",
        "config",
    } or "/cache/" in rel:
        tags.append("cabal_plan_or_cache_artifact")
        try:
            ta, tb = ba.decode("utf-8", "replace"), bb.decode("utf-8", "replace")
            facts["norm_text_equal"] = norm_text(ta) == norm_text(tb)
            if norm_text(ta) != norm_text(tb):
                ud = list(
                    difflib.unified_diff(
                        norm_text(ta).splitlines()[:40],
                        norm_text(tb).splitlines()[:40],
                        lineterm="",
                        n=1,
                    )
                )[:25]
                facts["diff_excerpt"] = "\n".join(ud)
        except Exception:
            tags.append("binary_decode_failed")
    elif name in {"setup", "genprimopcode", "happy", "ghc", "ghc-pkg", "haddock", "hpc", "hsc2hs"} or (
        bp.stat().st_mode & 0o111
    ):
        tags.append("executable_binary_macho_or_script")
        # UUID-like 16-byte early diffs?
        off = facts["first_diff_offset"]
        if off is not None and off < 4096:
            tags.append("early_binary_header_diff")
    elif name.endswith(".json") or "plan" in name:
        tags.append("json_or_plan_text")
    else:
        tags.append("unclassified_other")

    if STORE_RE_B.search(ba) or STORE_RE_B.search(bb):
        if "contains_store_path_bytes" not in tags:
            tags.append("contains_store_path_bytes")
        nba = STORE_RE_B.sub(b"/nix/store/<STORE>", ba)
        nbb = STORE_RE_B.sub(b"/nix/store/<STORE>", bb)
        facts["equal_after_store_norm"] = nba == nbb

    facts["refined_tags"] = sorted(set(tags))
    return facts


def _iface_key(parsed: dict[str, str]) -> str | None:
    return parsed.get("interface_hash") or parsed.get("iface_hash")


def classify_hi_pair(b: dict[str, str], c: dict[str, str]) -> str:
    """Corrected classifier: 9140 prints 'interface hash', not 'iface hash'."""
    if not b or not c:
        return "show_iface_error"
    src_eq = b.get("src_hash") == c.get("src_hash")
    abi_eq = b.get("ABI_hash") == c.get("ABI_hash")
    opt_eq = b.get("opt_hash") == c.get("opt_hash")
    iface_eq = _iface_key(b) == _iface_key(c)
    if src_eq and abi_eq and opt_eq and iface_eq:
        return "all_named_hashes_equal_byte_diff"
    if src_eq and abi_eq and opt_eq and not iface_eq:
        return "iface_hash_differs_abi_src_opt_equal"
    if src_eq and not abi_eq:
        return "abi_iface_propagation_src_equal"
    if not src_eq:
        return "src_hash_root"
    if not opt_eq:
        return "opt_hash_root"
    return "other_hash_mismatch"


def attribute_hi_byte_diffs(bmap: dict[str, Path], cmap: dict[str, Path]) -> dict:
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

    # Population previously labeled semantic_hashes_equal_byte_diff under the
    # 140000Z parser bug (interface hash not captured → iface_eq vacuously true).
    prior_semantic_like: list[str] = []
    classes: Counter[str] = Counter()
    for rel in hi_diff:
        ghc = choose_reader(rel)
        bp, cp = bmap[rel], cmap[rel]
        bparsed, _ = show_iface(ghc, bp)
        cparsed, _ = show_iface(ghc, cp)
        cls = classify_hi_pair(bparsed, cparsed)
        classes[cls] += 1
        # Reproduce 140000Z membership: ABI+src+opt equal (regardless of iface)
        if (
            bparsed
            and cparsed
            and bparsed.get("src_hash") == cparsed.get("src_hash")
            and bparsed.get("ABI_hash") == cparsed.get("ABI_hash")
            and bparsed.get("opt_hash") == cparsed.get("opt_hash")
        ):
            prior_semantic_like.append(rel)

    semantic_equal = prior_semantic_like  # study this 200-set under corrected labels

    # Full census over the 200
    first_off_hist: Counter[int] = Counter()
    size_delta: Counter[int] = Counter()
    be32_patterns: Counter[str] = Counter()
    text_diff_kinds: Counter[str] = Counter()
    import_hash_diff_n = 0
    norm_text_equal_n = 0
    full_text_equal_n = 0
    store_in_binary_n = 0
    equal_after_store_norm_n = 0
    probes: list[dict] = []

    # Stratified sample for deep text: first of each package + every 5th
    seen_pkg: set[str] = set()
    deep_sample: list[str] = []
    for rel in semantic_equal:
        pkg = rel.split("/")[2]
        if pkg not in seen_pkg:
            deep_sample.append(rel)
            seen_pkg.add(pkg)
    for i, rel in enumerate(semantic_equal):
        if i % 5 == 0 and rel not in deep_sample:
            deep_sample.append(rel)
    deep_sample = sorted(set(deep_sample))[:50]

    for rel in semantic_equal:
        bp, cp = bmap[rel], cmap[rel]
        ba, bb = bp.read_bytes(), cp.read_bytes()
        off = first_diff_offset(bp, cp)
        if off is not None:
            first_off_hist[off] += 1
            # interpret nearby as BE32 length-like fields
            for o in (off - (off % 4), off, max(0, off - 4)):
                va, vb = be32_at(ba, o), be32_at(bb, o)
                if va is not None and vb is not None and va != vb:
                    be32_patterns[f"off{o}:Δ{vb - va}"] += 1
                    break
        size_delta[len(bb) - len(ba)] += 1
        if STORE_RE_B.search(ba) or STORE_RE_B.search(bb):
            store_in_binary_n += 1
            if STORE_RE_B.sub(b"/nix/store/<STORE>", ba) == STORE_RE_B.sub(
                b"/nix/store/<STORE>", bb
            ):
                equal_after_store_norm_n += 1

    for rel in deep_sample:
        bp, cp = bmap[rel], cmap[rel]
        ghc = choose_reader(rel)
        bparsed, btext = show_iface(ghc, bp)
        cparsed, ctext = show_iface(ghc, cp)
        ba, bb = bp.read_bytes(), cp.read_bytes()
        off = first_diff_offset(bp, cp)
        nb, nc = norm_text(btext), norm_text(ctext)
        if btext == ctext:
            full_text_equal_n += 1
            text_diff_kinds["full_show_iface_equal"] += 1
        elif nb == nc:
            norm_text_equal_n += 1
            text_diff_kinds["norm_equal_raw_diff"] += 1
        else:
            text_diff_kinds["norm_text_differs"] += 1

        b_imps = set(IMPORT_LINE_RE.findall(btext))
        c_imps = set(IMPORT_LINE_RE.findall(ctext))
        imp_delta = sorted(b_imps.symmetric_difference(c_imps))
        if b_imps != c_imps:
            import_hash_diff_n += 1

        # line-level normalized diff categories
        line_kinds: Counter[str] = Counter()
        for line in difflib.unified_diff(nb.splitlines(), nc.splitlines(), lineterm=""):
            if line.startswith("+++") or line.startswith("---") or line.startswith("@@"):
                continue
            if line.startswith(("+", "-")):
                body = line[1:].strip()
                if body.startswith("import"):
                    line_kinds["import_usage_line"] += 1
                elif "hash" in body.lower() or "fingerprint" in body.lower():
                    line_kinds["hash_line"] += 1
                elif "/nix/store/" in body:
                    line_kinds["store_path_line"] += 1
                else:
                    line_kinds["other_line"] += 1

        region_hex = None
        if off is not None:
            ctx = 24
            region_hex = {
                "offset": off,
                "baseline": ba[max(0, off - 8) : off + ctx].hex(),
                "check": bb[max(0, off - 8) : off + ctx].hex(),
                "be32_baseline": be32_at(ba, off - (off % 4)),
                "be32_check": be32_at(bb, off - (off % 4)),
            }

        probes.append(
            {
                "rel": rel,
                "corrected_class": classify_hi_pair(bparsed, cparsed),
                "baseline_interface_hash": _iface_key(bparsed),
                "check_interface_hash": _iface_key(cparsed),
                "baseline_ABI_hash": bparsed.get("ABI_hash"),
                "check_ABI_hash": cparsed.get("ABI_hash"),
                "sizes": [len(ba), len(bb)],
                "first_diff_offset": off,
                "region": region_hex,
                "full_show_iface_equal": btext == ctext,
                "norm_show_iface_equal": nb == nc,
                "import_hash_set_equal": b_imps == c_imps,
                "import_hash_symmetric_diff_n": len(imp_delta),
                "line_diff_kinds": dict(line_kinds),
                "norm_diff_excerpt": "\n".join(
                    list(
                        difflib.unified_diff(
                            nb.splitlines(), nc.splitlines(), lineterm="", n=1
                        )
                    )[:35]
                )
                if nb != nc
                else "",
            }
        )

    # Facts about early header layout: magic + version
    header_fact = None
    if semantic_equal:
        rel0 = semantic_equal[0]
        ba = bmap[rel0].read_bytes()[:32]
        header_fact = {
            "sample_rel": rel0,
            "first_8_hex": ba[:8].hex(),
            "ascii_window": "".join(
                chr(x) if 32 <= x < 127 else "." for x in ba[:24]
            ),
            "note": "expect magic 01face64 then version encoding; first diffs cluster near offset 13",
        }

    return {
        "schema_version": 1,
        "kind": "hi-byte-diff-attribution",
        "not_an_oracle": True,
        "eligible_det_src_hi_diff": len(hi_diff),
        "corrected_classes_full_det_src": dict(classes),
        "prior_140000Z_semantic_like_n": len(semantic_equal),
        "prior_label_correction": (
            "140000Z 'semantic_hashes_equal_byte_diff' used HASH_RE without "
            "'interface hash' (9140 wording); iface_eq was vacuously true. "
            "Corrected class for that set is iface_hash_differs_abi_src_opt_equal."
        ),
        "first_diff_offset_histogram": {
            str(k): v for k, v in sorted(first_off_hist.items())
        },
        "size_delta_histogram": {
            str(k): v for k, v in sorted(size_delta.items())
        },
        "be32_delta_patterns_top": be32_patterns.most_common(20),
        "store_path_in_binary_n": store_in_binary_n,
        "equal_after_store_norm_n": equal_after_store_norm_n,
        "deep_sample_n": len(deep_sample),
        "deep_sample_text_kinds": dict(text_diff_kinds),
        "deep_sample_import_hash_diff_n": import_hash_diff_n,
        "deep_sample_full_text_equal_n": full_text_equal_n,
        "deep_sample_norm_text_equal_n": norm_text_equal_n,
        "header_layout_fact": header_fact,
        "probes": probes,
        "inferences": [],
        "facts": [
            f"prior_semantic_like_n={len(semantic_equal)}",
            f"corrected_classes={dict(classes)}",
            f"dominant_first_diff_offset={first_off_hist.most_common(1)}",
            f"store_embed_closes_byte_diff={equal_after_store_norm_n}/{store_in_binary_n}",
        ],
    }


def attribute_other_non_hi(bmap: dict[str, Path], cmap: dict[str, Path]) -> dict:
    common = set(bmap) & set(cmap)
    diffs = sorted(
        r
        for r in common
        if not r.endswith(".hi") and md5_file(bmap[r]) != md5_file(cmap[r])
    )
    others = [r for r in diffs if classify_non_hi_coarse(r) == "other_binary_or_text"]
    refined: Counter[str] = Counter()
    rows: list[dict] = []
    store_norm_closes = 0
    store_present = 0

    for rel in others:
        row = refine_other(rel, bmap[rel], cmap[rel])
        for t in row["refined_tags"]:
            refined[t] += 1
        if "contains_store_path_bytes" in row["refined_tags"]:
            store_present += 1
            if row.get("equal_after_store_norm"):
                store_norm_closes += 1
        if len(rows) < 40:
            rows.append(row)

    by_name = Counter(Path(r).name for r in others)
    by_pref = Counter(
        "/".join(r.split("/")[:3]) if "/" in r else r for r in others
    )

    return {
        "schema_version": 1,
        "kind": "non-hi-other-binary-attribution",
        "not_an_oracle": True,
        "total_non_hi_differ": len(diffs),
        "other_binary_or_text_n": len(others),
        "by_basename": dict(by_name.most_common()),
        "by_prefix3": dict(by_pref.most_common()),
        "refined_tag_counts": dict(refined),
        "store_path_present_n": store_present,
        "equal_after_store_norm_n": store_norm_closes,
        "samples": rows,
        "facts": [
            f"other_n={len(others)}",
            f"cabal_cache_build_file≈{refined.get('cabal_cache_build_file', 0)}",
            f"store_norm_closes={store_norm_closes}/{store_present}",
        ],
    }


def main() -> int:
    if not BASE.is_dir() or not CHECK.is_dir():
        print("missing outs", file=sys.stderr)
        return 1
    bmap, cmap = walk(BASE), walk(CHECK)

    hi = attribute_hi_byte_diffs(bmap, cmap)
    inferences: list[str] = []
    hist = hi["first_diff_offset_histogram"]
    corr = hi["corrected_classes_full_det_src"]
    if corr.get("iface_hash_differs_abi_src_opt_equal", 0) == hi[
        "prior_140000Z_semantic_like_n"
    ] and hi["prior_140000Z_semantic_like_n"]:
        inferences.append(
            "FACT correction: entire 140000Z 'semantic_hashes_equal_byte_diff' set "
            f"({hi['prior_140000Z_semantic_like_n']}) is "
            "iface_hash_differs_abi_src_opt_equal under a parser that reads "
            "9140 'interface hash'"
        )
    if hist.get("13") and int(hist["13"]) >= 0.8 * max(
        1, hi["prior_140000Z_semantic_like_n"]
    ):
        inferences.append(
            "Most studied .hi first differ at fixed offset 13 "
            "(post-magic/version header); correlates with interface-hash drift"
        )
    if hi["equal_after_store_norm_n"] == 0 and hi["store_path_in_binary_n"] == 0:
        inferences.append(
            "These .hi byte diffs are not explained by embedded nix store paths"
        )
    kinds = hi["deep_sample_text_kinds"]
    if kinds.get("norm_text_differs", 0) and hi["deep_sample_import_hash_diff_n"]:
        inferences.append(
            "Deep sample: normalized show-iface differs; import-usage fingerprint "
            "lines change alongside interface hash while ABI/src/opt stay equal"
        )
    elif kinds.get("full_show_iface_equal", 0) == hi["deep_sample_n"] and hi[
        "deep_sample_n"
    ]:
        inferences.append(
            "Deep sample: full show-iface text identical — unexpected given "
            "interface hash inequality; investigate"
        )
    hi["inferences"] = inferences
    (EV / "hi-byte-diff-attribution.json").write_text(
        json.dumps(hi, indent=2) + "\n", encoding="utf-8"
    )

    non = attribute_other_non_hi(bmap, cmap)
    (EV / "non-hi-other-attribution.json").write_text(
        json.dumps(non, indent=2) + "\n", encoding="utf-8"
    )

    conclusion = {
        "schema_version": 1,
        "kind": "causal-attribution-conclusion",
        "not_an_oracle": True,
        "package_id": "2026-08-31T150000Z-0020-rev49-c3-causal-attribution-byte-diff-nonhi",
        "cites": [
            "2026-08-31T140000Z-0020-rev49-c3-secondary-residual-isolation",
            "2026-08-31T140000Z-0020-rev49-c3-secondary-residual-isolation/REVIEW.md",
        ],
        "hi_prior_semantic_like_n": hi["prior_140000Z_semantic_like_n"],
        "hi_corrected_classes": corr,
        "hi_dominant_first_diff_offset": hist,
        "hi_inferences": inferences,
        "non_hi_other_n": non["other_binary_or_text_n"],
        "non_hi_refined_tags": non["refined_tag_counts"],
        "causal_lever_proven": False,
        "causal_lever_candidates": [],
        "implementation_permitted": False,
        "retry_permitted": False,
        "fix_permitted": False,
        "ac6": False,
        "push": False,
        "note": (
            "Attribution characterizes residual bytes/text and corrects the "
            "140000Z interface-hash parser gap; does not authorize Rule-14"
        ),
    }
    (EV / "conclusion.json").write_text(
        json.dumps(conclusion, indent=2) + "\n", encoding="utf-8"
    )
    print(json.dumps(conclusion, indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
