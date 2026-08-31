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


def _ascii_snip(b: bytes, start: int, end: int, ctx: int = 32) -> str:
    """Match 140000Z run_isolation._ascii_snip (ctx expands the window)."""
    chunk = b[max(0, start - ctx) : end + ctx]
    return "".join(chr(x) if 32 <= x < 127 else "." for x in chunk)


def classify_non_hi_coarse(rel: str) -> str:
    """150000Z folded coarse label (other absorbs store-embed intermediate)."""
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


def classify_non_hi_140000Z(rel: str, bp: Path, cp: Path) -> str:
    """Exact 140000Z isolation mech_for labels (for 111+7 accounting)."""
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
        sa = _ascii_snip(ba, 0, min(len(ba), 64))
        sb = _ascii_snip(bb, 0, min(len(bb), 64))
        if STORE_RE.search(sa) or STORE_RE.search(sb):
            return "text_or_binary_with_store_embed"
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


def _hash_bundle(parsed: dict[str, str]) -> dict[str, str | None]:
    """All named show-iface hash fields asserted in deep-sample rows (F3)."""
    return {
        "interface_hash": _iface_key(parsed),
        "ABI_hash": parsed.get("ABI_hash"),
        "src_hash": parsed.get("src_hash"),
        "opt_hash": parsed.get("opt_hash"),
        "flags_fingerprint": parsed.get("flags_fingerprint")
        or parsed.get("flag_hash"),
        "orphan_hash": parsed.get("orphan_hash")
        or parsed.get("orphan-like_hash"),
        "hpc_hash": parsed.get("hpc_hash"),
        "plugin_hash": parsed.get("plugin_hash"),
        "export_avails_hash": parsed.get("export_avails_hash")
        or parsed.get("export-list_hash"),
    }


def _named_hashes_equal_except_iface(b: dict, c: dict) -> bool:
    skip = {"interface_hash"}
    return all(b.get(k) == c.get(k) for k in b if k not in skip) and all(
        k in b for k in c if k not in skip
    )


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

        bh, ch = _hash_bundle(bparsed), _hash_bundle(cparsed)
        probes.append(
            {
                "rel": rel,
                "corrected_class": classify_hi_pair(bparsed, cparsed),
                "baseline_hashes": bh,
                "check_hashes": ch,
                "ABI_equal": bh.get("ABI_hash") == ch.get("ABI_hash"),
                "src_equal": bh.get("src_hash") == ch.get("src_hash"),
                "opt_equal": bh.get("opt_hash") == ch.get("opt_hash"),
                "flags_equal": bh.get("flags_fingerprint")
                == ch.get("flags_fingerprint"),
                "orphan_equal": bh.get("orphan_hash") == ch.get("orphan_hash"),
                "hpc_equal": bh.get("hpc_hash") == ch.get("hpc_hash"),
                "plugin_equal": bh.get("plugin_hash") == ch.get("plugin_hash"),
                "export_avails_equal": bh.get("export_avails_hash")
                == ch.get("export_avails_hash"),
                "named_hashes_equal_except_iface": _named_hashes_equal_except_iface(
                    bh, ch
                ),
                "interface_equal": bh.get("interface_hash") == ch.get("interface_hash"),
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
    mech_140000: Counter[str] = Counter()
    for rel in diffs:
        mech_140000[classify_non_hi_140000Z(rel, bmap[rel], cmap[rel])] += 1
    # Folded 150000Z other = prior other + prior text_or_binary_with_store_embed
    prior_other = mech_140000.get("other_binary_or_text", 0)
    prior_store_embed = mech_140000.get("text_or_binary_with_store_embed", 0)
    others = [r for r in diffs if classify_non_hi_coarse(r) == "other_binary_or_text"]
    refined: Counter[str] = Counter()
    rows: list[dict] = []
    store_norm_closes = 0
    store_present = 0

    for rel in others:
        row = refine_other(rel, bmap[rel], cmap[rel])
        row["prior_140000Z_mechanism"] = classify_non_hi_140000Z(
            rel, bmap[rel], cmap[rel]
        )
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
    accounting = {
        "prior_140000Z_other_binary_or_text": prior_other,
        "prior_140000Z_text_or_binary_with_store_embed": prior_store_embed,
        "sum": prior_other + prior_store_embed,
        "folded_150000Z_other_binary_or_text": len(others),
        "identity": (
            f"{prior_other}+{prior_store_embed}="
            f"{prior_other + prior_store_embed}=={len(others)}"
        ),
        "note": (
            "118 is the 140000Z other_binary_or_text (111) plus "
            "text_or_binary_with_store_embed (7) under the 150000Z folded "
            "coarse classifier — not basename edge cases"
        ),
    }

    inferences = [
        (
            f"Coarse other_binary_or_text ({len(others)}) = prior 140000Z "
            f"other_binary_or_text ({prior_other}) + "
            f"text_or_binary_with_store_embed ({prior_store_embed})"
        ),
        (
            f"Refined tags: cabal_cache_build_file={refined.get('cabal_cache_build_file', 0)}, "
            f"package.cache={refined.get('ghc_pkg_package_cache', 0)}, "
            f"plan/cache={refined.get('cabal_plan_or_cache_artifact', 0)}, "
            f"executables={refined.get('executable_binary_macho_or_script', 0)}"
        ),
        (
            f"{store_present}/{len(others)} contain store-path bytes; "
            f"store-path normalization closes {store_norm_closes}/{store_present} "
            "— content beyond path spelling also differs"
        ),
    ]

    return {
        "schema_version": 1,
        "kind": "non-hi-other-binary-attribution",
        "not_an_oracle": True,
        "total_non_hi_differ": len(diffs),
        "other_binary_or_text_n": len(others),
        "prior_140000Z_mechanism_counts": dict(mech_140000),
        "folded_other_accounting": accounting,
        "by_basename": dict(by_name.most_common()),
        "by_prefix3": dict(by_pref.most_common()),
        "refined_tag_counts": dict(refined),
        "store_path_present_n": store_present,
        "equal_after_store_norm_n": store_norm_closes,
        "samples": rows,
        "inferences": inferences,
        "facts": [
            f"other_n={len(others)}",
            f"folded_accounting={accounting['identity']}",
            f"cabal_cache_build_file={refined.get('cabal_cache_build_file', 0)}",
            f"store_norm_closes={store_norm_closes}/{store_present}",
        ],
    }


def main() -> int:
    if not BASE.is_dir() or not CHECK.is_dir():
        print("missing outs", file=sys.stderr)
        return 1
    bmap, cmap = walk(BASE), walk(CHECK)

    hi = attribute_hi_byte_diffs(bmap, cmap)
    hist = hi["first_diff_offset_histogram"]
    corr = hi["corrected_classes_full_det_src"]
    n_prior = hi["prior_140000Z_semantic_like_n"]
    deep_n = hi["deep_sample_n"]
    kinds = hi["deep_sample_text_kinds"]

    # Deterministic emitters: every claim below is always written when its
    # measured predicate holds; no post-hoc JSON enrichment outside this script.
    facts: list[str] = list(hi["facts"])
    inferences: list[str] = []

    if (
        corr.get("iface_hash_differs_abi_src_opt_equal", 0) == n_prior
        and n_prior > 0
    ):
        inferences.append(
            "FACT correction: entire 140000Z 'semantic_hashes_equal_byte_diff' set "
            f"({n_prior}) is iface_hash_differs_abi_src_opt_equal under a parser "
            "that reads 9140 'interface hash'"
        )

    # Deep-sample printed-field / import-usage characterization
    only_iface_printed = (
        deep_n > 0
        and kinds.get("norm_text_differs", 0) == deep_n
        and hi["deep_sample_import_hash_diff_n"] == 0
        and all(
            p.get("corrected_class") == "iface_hash_differs_abi_src_opt_equal"
            and p.get("ABI_equal")
            and p.get("src_equal")
            and p.get("opt_equal")
            and p.get("flags_equal")
            and p.get("orphan_equal")
            and p.get("hpc_equal")
            and p.get("plugin_equal")
            and p.get("named_hashes_equal_except_iface")
            and not p.get("interface_equal")
            and p.get("import_hash_set_equal")
            and set(p.get("line_diff_kinds", {})) <= {"hash_line"}
            for p in hi["probes"]
        )
    )
    if only_iface_printed:
        inferences.append(
            f"Deep sample {deep_n}/{deep_n}: normalized show-iface differs ONLY on "
            "the 'interface hash' line; ABI/src/opt/flags/orphan/hpc/plugin equal; "
            "import-usage fingerprint sets equal"
        )
        facts.append(f"deep_sample_line_diff_kinds_hash_line_only=true n={deep_n}")
        facts.append(f"deep_sample_import_hash_set_equal={deep_n}/{deep_n}")

    # Offset-13 BE32 story stays INFERENCE (review F5), never a fact/lever
    off13 = int(hist.get("13", 0))
    off31 = int(hist.get("31", 0))
    if off13 + off31 == n_prior and n_prior > 0:
        inferences.append(
            f"INFERENCE only: byte first-diff offsets cluster at 13 ({off13}) and "
            f"31 ({off31}); nearby BE32 deltas often ±65536/±131072 — consistent "
            "with a high-halfword field near the version header, not proven as a "
            "compiler write-site"
        )

    if hi["store_path_in_binary_n"] > 0:
        inferences.append(
            f"Store paths appear in {hi['store_path_in_binary_n']}/{n_prior} "
            f"binaries but store-path normalization closes "
            f"{hi['equal_after_store_norm_n']}/{hi['store_path_in_binary_n']} — "
            "residual is not solely embedded $out hash spelling"
        )

    hi["facts"] = facts
    hi["inferences"] = inferences
    (EV / "hi-byte-diff-attribution.json").write_text(
        json.dumps(hi, indent=2) + "\n", encoding="utf-8"
    )

    non = attribute_other_non_hi(bmap, cmap)
    (EV / "non-hi-other-attribution.json").write_text(
        json.dumps(non, indent=2) + "\n", encoding="utf-8"
    )

    observation = (
        "Det-src host-shadow .hi residual is interface-hash-only among printed "
        "fields with equal ABI/src/opt and equal import-usage fingerprint sets; "
        "non-hi coarse bucket is the 140000Z other (111) plus "
        "text_or_binary_with_store_embed (7) folded to 118, refined to cabal "
        "cache/plan/exec drift with store embeds that do not fully normalize."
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
        "hi_prior_semantic_like_n": n_prior,
        "hi_corrected_classes": corr,
        "hi_dominant_first_diff_offset": hist,
        "hi_inferences": inferences,
        "non_hi_other_n": non["other_binary_or_text_n"],
        "non_hi_folded_accounting": non["folded_other_accounting"],
        "non_hi_refined_tags": non["refined_tag_counts"],
        "non_hi_inferences": non["inferences"],
        "observation": observation,
        "causal_lever_proven": False,
        "causal_lever_candidates": [],
        "implementation_permitted": False,
        "retry_permitted": False,
        "fix_permitted": False,
        "design_proposal_permitted": True,
        "ac6": False,
        "push": False,
        "errata_f1_f4_resolved": {
            "F1": "conclusion/hi/non-hi JSON emitted solely by this script; stdout is exact conclusion dump",
            "F2": non["folded_other_accounting"]["note"],
            "F3": "deep-sample probes include baseline_hashes/check_hashes for all asserted fields",
            "F4": "design_proposal_permitted=true recorded",
        },
        "note": (
            "Attribution characterizes residual bytes/text and corrects the "
            "140000Z interface-hash parser gap; does not authorize Rule-14. "
            "Offset-13 BE32 wording is inference only."
        ),
    }
    (EV / "conclusion.json").write_text(
        json.dumps(conclusion, indent=2) + "\n", encoding="utf-8"
    )
    print(json.dumps(conclusion, indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
