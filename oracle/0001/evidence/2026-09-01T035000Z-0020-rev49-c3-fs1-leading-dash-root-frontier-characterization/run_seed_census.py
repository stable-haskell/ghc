#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Stage2 equal-import seed census (035000Z leading-dash).

Preserved outs only. Frontier: stage2/src/**/.p-det-optp-out-stable/**/build/**/*.hi
that differ by MD5. No build / retry / Rule-14 / AC6.

Preserves 252000Z errata: do not broaden host-ghc UUID/codesign proof to all tools.
Package-db / cabal / setup channels remain open unless this census excludes them
(it does not — they are outside this .hi frontier).
"""
from __future__ import annotations

import concurrent.futures
import hashlib
import json
import os
import re
import subprocess
import tempfile
from collections import Counter, defaultdict
from pathlib import Path

EV = Path(__file__).resolve().parent
BASE = Path("/nix/store/6zcyg977wp2g2rqlvni597wsssl3s0i9-ghc-jvm-native-oracle-9.14")
CHECK = Path("/nix/store/r6za2zfbif1ig8ad73l9cy9dk6yljy5f-ghc-jvm-native-oracle-9.14")
BASE_HASH = "6zcyg977wp2g2rqlvni597wsssl3s0i9"
CHECK_HASH = "r6za2zfbif1ig8ad73l9cy9dk6yljy5f"
GHC = str(BASE / "bin/ghc")
PROBE = EV / "one-off-probe" / "ProbeWriteSiteUsageOutRestore"

HASH_RE = re.compile(
    r"^\s*(iface hash|interface hash|ABI hash|src hash|opt hash|flag hash|"
    r"export-list hash|export avails hash|orphan hash|orphan-like hash|"
    r"hpc hash|plugin hash|flags: fingerprint):\s*([0-9a-f]+)",
    re.MULTILINE,
)
IMPORT_RE = re.compile(
    r"^\s*import\s+.*?([A-Za-z0-9_.]+)\s+[^\n]*?([0-9a-f]{32})",
    re.MULTILINE,
)


def md5_file(p: Path) -> str:
    h = hashlib.md5()
    with p.open("rb") as f:
        for chunk in iter(lambda: f.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def list_det_src_diff_hi() -> list[str]:
    out: list[str] = []
    root = BASE / "stage2" / "src"
    for dp, _, fns in os.walk(root):
        for fn in fns:
            if not fn.endswith(".hi"):
                continue
            bp = Path(dp) / fn
            rel = str(bp.relative_to(BASE))
            if ".p-det-optp-out-stable" not in rel or "/build/" not in rel:
                continue
            cp = CHECK / rel
            if not cp.is_file():
                continue
            if md5_file(bp) != md5_file(cp):
                out.append(rel)
    return sorted(out)


def show_iface(hi: Path) -> tuple[dict[str, str], list[tuple[str, str]], str]:
    try:
        r = subprocess.run(
            [GHC, "--show-iface", str(hi)],
            capture_output=True,
            text=True,
            timeout=90,
            check=False,
        )
    except (OSError, subprocess.TimeoutExpired) as exc:
        return {}, [], f"ERROR:{exc}"
    text = (r.stdout or "") + (r.stderr or "")
    hashes = {m.group(1): m.group(2) for m in HASH_RE.finditer(text)}
    imps = IMPORT_RE.findall(text)
    return hashes, imps, text


def classify_pair(rel: str) -> dict:
    hb, ib, tb = show_iface(BASE / rel)
    hc, ic, tc = show_iface(CHECK / rel)
    mb = {m: h for m, h in ib}
    mc = {m: h for m, h in ic}
    same_mods = set(mb) == set(mc)
    deps_equal = same_mods and all(mb[m] == mc[m] for m in mb)
    hash_fields = sorted(set(hb) | set(hc))
    differing_fields = []
    equal_fields = []
    for f in hash_fields:
        vb, vc = hb.get(f), hc.get(f)
        if vb is None or vc is None:
            continue
        if vb == vc:
            equal_fields.append(f)
        else:
            differing_fields.append(f)
    ihb = hb.get("iface hash") or hb.get("interface hash")
    ihc = hc.get("iface hash") or hc.get("interface hash")
    kind = "seed_equal_imports" if deps_equal else "propagation_or_unequal_imports"
    if not same_mods:
        kind = "import_set_mismatch"
    return {
        "rel": rel,
        "pkg": rel.split("/")[2] if rel.startswith("stage2/src/") else "?",
        "kind": kind,
        "n_imports_base": len(mb),
        "n_imports_check": len(mc),
        "deps_equal": deps_equal,
        "iface_hash_base": ihb,
        "iface_hash_check": ihc,
        "iface_hash_differs": bool(ihb and ihc and ihb != ihc),
        "differing_printed_hash_fields": differing_fields,
        "equal_printed_hash_fields": equal_fields,
        "abi_equal": hb.get("ABI hash") == hc.get("ABI hash")
        and hb.get("ABI hash") is not None,
        "src_equal": hb.get("src hash") == hc.get("src hash")
        and hb.get("src hash") is not None,
        "opt_equal": hb.get("opt hash") == hc.get("opt hash")
        if ("opt hash" in hb or "opt hash" in hc)
        else None,
        "error": tb.startswith("ERROR:") or tc.startswith("ERROR:"),
    }


def run_probe(rel: str) -> dict[str, str]:
    r = subprocess.run(
        [
            str(PROBE),
            str(BASE / rel),
            str(CHECK / rel),
            BASE_HASH,
            CHECK_HASH,
            "deadbeefdeadbeefdeadbeefdeadbeef",
        ],
        capture_output=True,
        text=True,
        timeout=180,
        check=False,
    )
    raw = (r.stdout or "") + (r.stderr or "")
    parsed: dict[str, str] = {"_exit": str(r.returncode)}
    for line in raw.splitlines():
        if "=" in line:
            k, _, v = line.partition("=")
            parsed[k.strip()] = v.strip()
    # reverse rewrite control
    data = (CHECK / rel).read_bytes()
    n_base = data.count(BASE_HASH.encode())
    n_check = data.count(CHECK_HASH.encode())
    rev = data.replace(BASE_HASH.encode(), CHECK_HASH.encode())
    with tempfile.NamedTemporaryFile(suffix=".hi", delete=False) as f:
        f.write(rev)
        revp = f.name
    try:
        r2 = subprocess.run(
            [
                str(PROBE),
                str(BASE / rel),
                revp,
                BASE_HASH,
                CHECK_HASH,
                "deadbeefdeadbeefdeadbeefdeadbeef",
            ],
            capture_output=True,
            text=True,
            timeout=180,
            check=False,
        )
        raw2 = (r2.stdout or "") + (r2.stderr or "")
        rev_parsed: dict[str, str] = {}
        for line in raw2.splitlines():
            if "=" in line:
                k, _, v = line.partition("=")
                rev_parsed[k.strip()] = v.strip()
    finally:
        Path(revp).unlink(missing_ok=True)
    return {
        "as_is": {k: v for k, v in parsed.items() if not k.startswith("_")},
        "reverse": rev_parsed,
        "check_hi_baseline_hash_n": str(n_base),
        "check_hi_check_hash_n": str(n_check),
        "probe_exit": parsed.get("_exit", "?"),
    }


def seed_class_from_probe(p: dict) -> str:
    a = p.get("as_is") or {}
    r = p.get("reverse") or {}
    if (
        a.get("baseline_consistent") == "True"
        and a.get("check_as_is_matches_stored_check") == "False"
        and a.get("restore_matches_stored_check") == "True"
        and a.get("neg_subst_matches_stored_check") == "False"
        and r.get("check_as_is_matches_stored_check") == "True"
        and int(p.get("check_hi_baseline_hash_n") or "0") > 0
        and int(p.get("check_hi_check_hash_n") or "0") == 0
    ):
        return "usagefile_out_selfref_nix_scratch_to_canonical_remap"
    if a.get("restore_matches_stored_check") == "True" and (
        a.get("check_as_is_matches_stored_check") == "False"
    ):
        return "usagefile_out_selfref_partial_controls"
    if a.get("baseline_consistent") == "True" and a.get(
        "check_as_is_matches_stored_check"
    ) == "True":
        return "self_consistent_both_other_cause"
    return "unclassified_or_probe_failure"


def main() -> int:
    assert PROBE.is_file(), "compile probe first"
    diffs = list_det_src_diff_hi()
    (EV / "frontier-diff-list.json").write_text(
        json.dumps(
            {
                "schema_version": 1,
                "kind": "det-src-stage2-diff-hi-list",
                "not_an_oracle": True,
                "n": len(diffs),
                "rels": diffs,
            },
            indent=2,
        )
        + "\n",
        encoding="utf-8",
    )

    # Parallel show-iface classification
    rows: list[dict] = []
    with concurrent.futures.ThreadPoolExecutor(max_workers=6) as ex:
        futs = {ex.submit(classify_pair, rel): rel for rel in diffs}
        for fut in concurrent.futures.as_completed(futs):
            rows.append(fut.result())
    rows.sort(key=lambda r: r["rel"])

    kind_counts = Counter(r["kind"] for r in rows)
    seeds = [r for r in rows if r["kind"] == "seed_equal_imports"]
    props = [r for r in rows if r["kind"] == "propagation_or_unequal_imports"]
    mismatches = [r for r in rows if r["kind"] == "import_set_mismatch"]

    # Differing field histogram among seeds
    field_hist = Counter()
    for s in seeds:
        key = tuple(s["differing_printed_hash_fields"]) or ("(none_printed)",)
        field_hist[str(list(key))] += 1

    # Probe every seed (bounded frontier — expected << 271)
    probe_results = []
    class_counts = Counter()
    for i, s in enumerate(seeds):
        pr = run_probe(s["rel"])
        cls = seed_class_from_probe(pr)
        class_counts[cls] += 1
        row = {
            "rel": s["rel"],
            "pkg": s["pkg"],
            "differing_printed_hash_fields": s["differing_printed_hash_fields"],
            "equal_printed_hash_fields": s["equal_printed_hash_fields"],
            "abi_equal": s["abi_equal"],
            "src_equal": s["src_equal"],
            "iface_hash_base": s["iface_hash_base"],
            "iface_hash_check": s["iface_hash_check"],
            "seed_class": cls,
            "probe": pr,
        }
        probe_results.append(row)
        # write first few raw for evidence
        if i < 5:
            (EV / "probe-outputs" / f"seed-{i:02d}.json").write_text(
                json.dumps(row, indent=2) + "\n", encoding="utf-8"
            )

    all_same_class = (
        len(class_counts) == 1
        and "usagefile_out_selfref_nix_scratch_to_canonical_remap" in class_counts
    )
    uniform_remap = all(
        r["seed_class"] == "usagefile_out_selfref_nix_scratch_to_canonical_remap"
        for r in probe_results
    )

    # Propagation map: for each prop module, note whether any import iface hash differs
    prop_sample = []
    for r in props[:50]:
        prop_sample.append(
            {
                "rel": r["rel"],
                "pkg": r["pkg"],
                "differing_printed_hash_fields": r["differing_printed_hash_fields"],
                "abi_equal": r["abi_equal"],
                "src_equal": r["src_equal"],
            }
        )

    facts = [
        {
            "id": "F1",
            "label": "FACT",
            "text": f"Det-src stage2 build frontier has {len(diffs)} MD5-differing .hi across {len({r['pkg'] for r in rows})} packages.",
        },
        {
            "id": "F2",
            "label": "FACT",
            "text": f"Equal-import seeds={len(seeds)}; propagation/unequal-import={len(props)}; import-set mismatch={len(mismatches)}.",
        },
        {
            "id": "F3",
            "label": "FACT",
            "text": f"Probed all {len(probe_results)} seeds; class counts={dict(class_counts)}.",
        },
        {
            "id": "F4",
            "label": "FACT",
            "text": (
                "All probed seeds match usagefile_out_selfref_nix_scratch_to_canonical_remap"
                if uniform_remap
                else "NOT all seeds share a single UsageFile/$out remap class — see class_counts."
            ),
        },
        {
            "id": "F5",
            "label": "FACT",
            "text": (
                "This census does not exclude package-db / cabal cache / setup-config "
                "channels (outside the det-src .hi frontier); they remain open."
            ),
        },
        {
            "id": "F6",
            "label": "FACT",
            "text": (
                "252000Z errata preserved: host-ghc UUID/codesign proof is not broadened "
                "to all stage1 tools in this package."
            ),
        },
    ]
    inferences = [
        {
            "id": "I1",
            "label": "INFERENCE",
            "text": (
                "Within the det-src stage2 .hi frontier, independent equal-import seeds "
                "are uniformly explained by UsageFile $out self-ref + Nix scratch→canonical remap."
                if uniform_remap
                else "Seed classes are not uniform; a single UsageFile/$out fix surface is not yet justified from this census alone."
            ),
        },
        {
            "id": "I2",
            "label": "INFERENCE",
            "text": (
                f"Most frontier diffs are non-seeds ({len(props)}/{len(diffs)}), consistent with import-hash propagation from seeds."
            ),
        },
    ]
    hypotheses = [
        {
            "id": "H1",
            "label": "HYPOTHESIS",
            "text": (
                "A single minimal pre-hash UsageFile/$out stabilization (or equivalent) "
                "could address the det-src seed class — pending independent review before "
                "naming a fix surface or opening TDD design."
                if uniform_remap
                else "Multiple seed mechanisms may coexist; do not name a single fix surface yet."
            ),
        },
        {
            "id": "H2",
            "label": "HYPOTHESIS",
            "text": "Package-db/cabal/setup residuals remain possible orthogonal channels.",
        },
    ]

    controls = {
        "positive_baseline_consistent_all_seeds": all(
            (r["probe"]["as_is"].get("baseline_consistent") == "True")
            for r in probe_results
        )
        if probe_results
        else None,
        "negative_deadbeef_all_seeds": all(
            (r["probe"]["as_is"].get("neg_subst_matches_stored_check") == "False")
            for r in probe_results
        )
        if probe_results
        else None,
        "as_is_check_inconsistent_all_seeds": all(
            (r["probe"]["as_is"].get("check_as_is_matches_stored_check") == "False")
            for r in probe_results
        )
        if probe_results
        else None,
        "restore_matches_all_seeds": all(
            (r["probe"]["as_is"].get("restore_matches_stored_check") == "True")
            for r in probe_results
        )
        if probe_results
        else None,
        "reverse_self_consistent_all_seeds": all(
            (r["probe"]["reverse"].get("check_as_is_matches_stored_check") == "True")
            for r in probe_results
        )
        if probe_results
        else None,
    }

    summary = {
        "schema_version": 1,
        "kind": "stage2-seed-census-summary",
        "not_an_oracle": True,
        "package_id": EV.name,
        "prior_frontier_review": "2026-08-31T252000Z-0020-rev49-c3-simple-include-root-frontier-review",
        "baseline_out": str(BASE),
        "check_out": str(CHECK),
        "frontier": "stage2/src/**/.p-det-optp-out-stable/**/build/**/*.hi MD5-differing",
        "n_frontier_diff_hi": len(diffs),
        "kind_counts": dict(kind_counts),
        "n_seeds": len(seeds),
        "n_propagation": len(props),
        "seed_class_counts": dict(class_counts),
        "all_seeds_same_usagefile_out_remap_class": uniform_remap,
        "seed_printed_field_diff_histogram": dict(field_hist),
        "controls": controls,
        "facts": facts,
        "inferences": inferences,
        "hypotheses": hypotheses,
        "channels_still_open": [
            "package_db",
            "cabal_cache_config",
            "setup_config",
            "stage1_tool_exes_beyond_host_ghc_uuid_codesign",
            "non_det_src_stage2_hi_population",
        ],
        "permissions": {
            "implementation_permitted": False,
            "retry_permitted": False,
            "rule14_permitted": False,
            "build_permitted": False,
            "fix_permitted": False,
            "ac6": False,
            "push": False,
        },
        "errata_preserved_from_252000Z": [
            "Do not claim tools cannot seed stage2 from UUID/codesign strip alone",
            "Codesign+UUID equality proven for host ghc only",
            "Package-db residual open not assumed causal",
        ],
    }

    (EV / "classification.json").write_text(
        json.dumps(
            {"schema_version": 1, "kind": "frontier-classification", "rows": rows},
            indent=2,
        )
        + "\n",
        encoding="utf-8",
    )
    (EV / "seed-probe-results.json").write_text(
        json.dumps(
            {
                "schema_version": 1,
                "kind": "seed-probe-results",
                "n": len(probe_results),
                "results": probe_results,
            },
            indent=2,
        )
        + "\n",
        encoding="utf-8",
    )
    (EV / "propagation-sample.json").write_text(
        json.dumps(
            {
                "schema_version": 1,
                "kind": "propagation-sample",
                "n_total_propagation": len(props),
                "sample": prop_sample,
            },
            indent=2,
        )
        + "\n",
        encoding="utf-8",
    )
    (EV / "experiment-summary.json").write_text(
        json.dumps(summary, indent=2) + "\n", encoding="utf-8"
    )
    conclusion = {
        "schema_version": 1,
        "kind": "stage2-seed-census-conclusion",
        "not_an_oracle": True,
        "package_id": EV.name,
        "verdict": "SEED_CENSUS_COMPLETE_DET_SRC_FRONTIER",
        "n_frontier_diff_hi": len(diffs),
        "n_seeds": len(seeds),
        "n_propagation": len(props),
        "all_seeds_same_usagefile_out_remap_class": uniform_remap,
        "seed_class": (
            "usagefile_out_selfref_nix_scratch_to_canonical_remap"
            if uniform_remap
            else "mixed"
        ),
        "single_fix_surface_justified_by_this_package_alone": False,
        "note": "Naming a fix surface / opening TDD design requires independent review of this census.",
        "implementation_permitted": False,
        "retry_permitted": False,
        "rule14_permitted": False,
        "build_permitted": False,
        "fix_permitted": False,
        "ac6": False,
        "push": False,
        "channels_still_open": summary["channels_still_open"],
        "controls": controls,
        "facts": facts,
        "inferences": inferences,
        "hypotheses": hypotheses,
    }
    (EV / "conclusion.json").write_text(
        json.dumps(conclusion, indent=2) + "\n", encoding="utf-8"
    )
    print(json.dumps({k: summary[k] for k in summary if k not in ("facts", "inferences", "hypotheses")}, indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
