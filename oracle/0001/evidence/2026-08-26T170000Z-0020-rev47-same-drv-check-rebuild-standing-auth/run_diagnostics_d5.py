#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""D5 read-only: Paths_* usage/import hashes vs dependency .hi fields.

Does not assume hash field meanings — only reports observed equality.
No nix-build. No fix. No commit.
"""
from __future__ import annotations

import hashlib
import json
import os
import re
import subprocess
import time
from pathlib import Path

EV = Path(__file__).resolve().parent
OUT = EV / "deep-triage" / "diagnostics-d5"
ORIG = Path("/nix/store/rrrvffhfj1mcdsxc4bbnaz6d5p4h3l0w-ghc-jvm-native-oracle-9.14")
CHECK = Path("/nix/store/mbc1anadgvqxnf2rpl25cxp9rzwq3njm-ghc-jvm-native-oracle-9.14")
GHC = str(ORIG / "bin/ghc")
D3_SHOW = EV / "deep-triage" / "diagnostics-d1-d3" / "d3-paths-trace" / "show-iface"

STORE_RE = re.compile(r"/nix/store/[0-9a-z]{32}-ghc-jvm-native-oracle-9\.14")
NONCE_RE = re.compile(r"/nix/var/nix/builds/nix-\d+-\d+")

HEADER_FIELDS = [
    "ABI hash",
    "interface hash",
    "export avails hash",
    "orphan-like hash",
    "src hash",
    "flags: fingerprint",
    "opt hash",
    "hpc hash",
    "plugin hash",
    "orphan hash",
]

TARGETS = [
    {
        "id": "Paths_Cabal",
        "hi_rel": "lib/aarch64-apple-darwin/Cabal-3.17.0.1/Paths_Cabal.hi",
        "d3_stem": "lib_aarch64-apple-darwin_Cabal-3.17.0.1_Paths_Cabal.hi",
    },
    {
        "id": "Paths_haddock_api",
        "hi_rel": "lib/aarch64-apple-darwin/haddock-api-2.33.0/Paths_haddock_api.hi",
        "d3_stem": "lib_aarch64-apple-darwin_haddock-api-2.33.0_Paths_haddock_api.hi",
    },
]

# Candidate package dirs under lib/aarch64-apple-darwin for resolving modules
CANDIDATE_PKGS = [
    "base-4.22.0.0",
    "ghc-internal-9.1400.0",
    "ghc-prim-0.13.1",
]


def strip_env() -> dict[str, str]:
    return {
        k: v
        for k, v in os.environ.items()
        if not any(
            x in k.upper()
            for x in ("KEY", "TOKEN", "SECRET", "PASSWORD", "CREDENTIAL", "SSH_AUTH")
        )
    }


def normalize_iface_text(t: str) -> str:
    t = STORE_RE.sub("/nix/store/<OUT>-ghc-jvm-native-oracle-9.14", t)
    t = NONCE_RE.sub("/nix/var/nix/builds/<NONCE>", t)
    return t


def sha256_file(p: Path) -> str:
    h = hashlib.sha256()
    with p.open("rb") as f:
        for chunk in iter(lambda: f.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def show_iface(hi: Path) -> tuple[str, int]:
    p = subprocess.run(
        [GHC, "--show-iface", str(hi)],
        capture_output=True,
        text=True,
        timeout=60,
        env=strip_env(),
        check=False,
    )
    return (p.stdout or "") + (p.stderr or ""), p.returncode


def extract_header_fields(text: str) -> dict[str, str | None]:
    out: dict[str, str | None] = {}
    for key in HEADER_FIELDS:
        if key == "flags: fingerprint":
            m = re.search(r"flags:\s*fingerprint:\s*(\S+)", text)
        else:
            m = re.search(rf"(?m)^\s*{re.escape(key)}:\s*(\S+)", text)
        out[key] = m.group(1) if m else None
    return out


def extract_usages(text: str) -> dict:
    """Parse Self-Recomp usages block. Preserve exact lines."""
    m = re.search(r"(?ms)^\s*usages:\s*\[(.*?)\]\s*$", text)
    if not m:
        # fallback: non-multiline greedy to orphan hash
        m = re.search(r"usages:\s*\[(.*?)\n\s*orphan hash:", text, re.S)
    raw = m.group(1) if m else ""
    imports = []
    deps_files = []
    for im in re.finditer(
        r"import\s+(-/?/?)\s+(\S+)\s+([0-9a-f]{32})", raw
    ):
        imports.append(
            {
                "raw_kind": im.group(1),
                "module": im.group(2),
                "hash": im.group(3),
                "exact_token": im.group(0),
            }
        )
    for df in re.finditer(
        r'addDependentFile\s+"([^"]+)"\s+([0-9a-f]{32})', raw
    ):
        deps_files.append(
            {
                "path": df.group(1),
                "hash": df.group(2),
                "exact_token": df.group(0),
            }
        )
    return {
        "raw_usages_inner": raw.strip(),
        "imports": imports,
        "addDependentFile": deps_files,
    }


def extract_dep_sections(text: str) -> dict:
    def grab(label: str) -> str | None:
        m = re.search(rf"(?m)^{re.escape(label)}:(.*)$", text)
        if not m:
            return None
        # include continuation indented lines until next non-indented key-ish
        lines = [m.group(1).strip()]
        start = m.end()
        for line in text[start:].splitlines()[1:]:
            if line.startswith(" ") or line.startswith("\t"):
                lines.append(line.strip())
            else:
                break
        return " ".join(x for x in lines if x)

    return {
        "direct module dependencies": grab("direct module dependencies"),
        "boot module dependencies": grab("boot module dependencies"),
        "direct package dependencies": grab("direct package dependencies"),
        "plugin package dependencies": grab("plugin package dependencies"),
        "trusted package dependencies": grab("trusted package dependencies"),
        "orphans": grab("orphans"),
        "family instance modules": grab("family instance modules"),
    }


def first_line_diff(a: str, b: str) -> dict | None:
    la = a.splitlines()
    lb = b.splitlines()
    for i, (x, y) in enumerate(zip(la, lb)):
        if x != y:
            return {
                "line_index_0based": i,
                "line_number_1based": i + 1,
                "orig": x,
                "check": y,
            }
    if len(la) != len(lb):
        return {
            "line_index_0based": min(len(la), len(lb)),
            "line_number_1based": min(len(la), len(lb)) + 1,
            "orig_len": len(la),
            "check_len": len(lb),
            "orig": la[min(len(la), len(lb)) :][:3] if len(la) > len(lb) else None,
            "check": lb[min(len(la), len(lb)) :][:3] if len(lb) > len(la) else None,
        }
    return None


def resolve_module_hi(module: str) -> list[str]:
    """Return relative lib/… paths that could implement module."""
    parts = module.replace(".", "/") + ".hi"
    hits = []
    lib = ORIG / "lib" / "aarch64-apple-darwin"
    for pkg in CANDIDATE_PKGS:
        p = lib / pkg / parts
        if p.is_file():
            hits.append(f"lib/aarch64-apple-darwin/{pkg}/{parts}")
    # also search under base for re-exports if not found
    if not hits:
        for p in (ORIG / "lib" / "aarch64-apple-darwin").rglob(Path(parts).name):
            if p.as_posix().endswith("/" + parts):
                hits.append(str(p.relative_to(ORIG)))
                if len(hits) >= 5:
                    break
    return hits


def match_usage_hash_to_fields(usage_hash: str, dep_fields: dict) -> list[str]:
    """Observed equality only — no semantic claim."""
    return [k for k, v in dep_fields.items() if v == usage_hash]


def analyze_dependency(module: str, usage_hash: str) -> dict:
    candidates = resolve_module_hi(module)
    rows = []
    for rel in candidates:
        ao = ORIG / rel
        ac = CHECK / rel
        row: dict = {
            "hi_rel": rel,
            "exists_orig": ao.is_file(),
            "exists_check": ac.is_file(),
        }
        if not (row["exists_orig"] and row["exists_check"]):
            rows.append(row)
            continue
        row["sha256_orig"] = sha256_file(ao)
        row["sha256_check"] = sha256_file(ac)
        row["raw_hi_equal"] = row["sha256_orig"] == row["sha256_check"]
        to, rc_o = show_iface(ao)
        tc, rc_c = show_iface(ac)
        row["show_iface_rc_orig"] = rc_o
        row["show_iface_rc_check"] = rc_c
        no = normalize_iface_text(to)
        nc = normalize_iface_text(tc)
        fo = extract_header_fields(no)
        fc = extract_header_fields(nc)
        row["fields_orig"] = fo
        row["fields_check"] = fc
        row["fields_equal"] = fo == fc
        row["usage_hash"] = usage_hash
        row["usage_hash_matches_fields_orig"] = match_usage_hash_to_fields(
            usage_hash, fo
        )
        row["usage_hash_matches_fields_check"] = match_usage_hash_to_fields(
            usage_hash, fc
        )
        # field-wise diffs
        field_diffs = {}
        for k in HEADER_FIELDS:
            if fo.get(k) != fc.get(k):
                field_diffs[k] = {"orig": fo.get(k), "check": fc.get(k)}
        row["header_field_diffs"] = field_diffs
        row["norm_iface_equal"] = no == nc
        if no != nc:
            row["first_norm_line_diff"] = first_line_diff(no, nc)
        # preserve excerpts of header
        row["header_excerpt_orig"] = "\n".join(no.splitlines()[7:20])
        row["header_excerpt_check"] = "\n".join(nc.splitlines()[7:20])
        rows.append(row)
    # pick preferred candidate: prefer match of usage hash to a field
    preferred = None
    for r in rows:
        if r.get("usage_hash_matches_fields_orig"):
            preferred = r["hi_rel"]
            break
    if preferred is None and rows:
        preferred = rows[0].get("hi_rel")
    return {
        "module": module,
        "usage_hash": usage_hash,
        "candidates": rows,
        "preferred_hi_rel": preferred,
    }


def transitive_first_divergence(seed_modules: list[str], max_depth: int = 2) -> dict:
    """BFS over import usages of differing preferred deps; stop at first diverging module.

    Only expands modules whose preferred .hi has any header field diff.
    """
    seen = set()
    queue = [(m, 0, [m]) for m in seed_modules]
    divergences = []
    equal_leaves = []
    while queue:
        mod, depth, path = queue.pop(0)
        if mod in seen or depth > max_depth:
            continue
        seen.add(mod)
        # need usage hash from somewhere — re-resolve via show-iface of preferred hi
        cands = resolve_module_hi(mod)
        if not cands:
            divergences.append(
                {
                    "module": mod,
                    "path": path,
                    "depth": depth,
                    "status": "hi_not_found",
                }
            )
            continue
        # analyze without a known usage hash (use interface hash compare only)
        rel = cands[0]
        # Prefer ghc-internal for GHC.Internal.*, base for others
        if mod.startswith("GHC.Internal."):
            for c in cands:
                if "/ghc-internal-" in c:
                    rel = c
                    break
        elif not mod.startswith("GHC."):
            for c in cands:
                if "/base-" in c:
                    rel = c
                    break
        ao, ac = ORIG / rel, CHECK / rel
        if not (ao.is_file() and ac.is_file()):
            divergences.append(
                {
                    "module": mod,
                    "path": path,
                    "depth": depth,
                    "status": "missing_side",
                    "hi_rel": rel,
                }
            )
            continue
        to = normalize_iface_text(show_iface(ao)[0])
        tc = normalize_iface_text(show_iface(ac)[0])
        fo, fc = extract_header_fields(to), extract_header_fields(tc)
        diffs = {k: {"orig": fo.get(k), "check": fc.get(k)} for k in HEADER_FIELDS if fo.get(k) != fc.get(k)}
        raw_eq = sha256_file(ao) == sha256_file(ac)
        entry = {
            "module": mod,
            "path": path,
            "depth": depth,
            "hi_rel": rel,
            "raw_hi_equal": raw_eq,
            "header_field_diffs": diffs,
            "fields_orig": fo,
            "fields_check": fc,
        }
        if not diffs and raw_eq:
            entry["status"] = "equal"
            equal_leaves.append(entry)
            continue
        entry["status"] = "diverges"
        entry["first_norm_line_diff"] = first_line_diff(to, tc)
        divergences.append(entry)
        if depth < max_depth:
            usages = extract_usages(to)
            for im in usages["imports"]:
                if im["module"] not in seen:
                    queue.append((im["module"], depth + 1, path + [im["module"]]))
    # first-divergence = divergences at minimal depth
    min_depth = min((d["depth"] for d in divergences if d.get("status") == "diverges"), default=None)
    first = [d for d in divergences if d.get("status") == "diverges" and d["depth"] == min_depth]
    return {
        "max_depth": max_depth,
        "divergences": divergences,
        "equal_leaves_sampled": equal_leaves[:20],
        "first_divergence_min_depth": min_depth,
        "first_divergences_at_min_depth": first,
    }


def analyze_target(tgt: dict) -> dict:
    # Prefer fresh show-iface; also keep D3 norm texts for cross-check
    to_raw, rc_o = show_iface(ORIG / tgt["hi_rel"])
    tc_raw, rc_c = show_iface(CHECK / tgt["hi_rel"])
    to = normalize_iface_text(to_raw)
    tc = normalize_iface_text(tc_raw)

    show_dir = OUT / "show-iface"
    show_dir.mkdir(parents=True, exist_ok=True)
    (show_dir / f"{tgt['id']}.orig.norm.txt").write_text(to, encoding="utf-8")
    (show_dir / f"{tgt['id']}.check.norm.txt").write_text(tc, encoding="utf-8")
    (show_dir / f"{tgt['id']}.orig.raw.txt").write_text(to_raw, encoding="utf-8")
    (show_dir / f"{tgt['id']}.check.raw.txt").write_text(tc_raw, encoding="utf-8")

    fo, fc = extract_header_fields(to), extract_header_fields(tc)
    uo, uc = extract_usages(to), extract_usages(tc)
    do, dc = extract_dep_sections(to), extract_dep_sections(tc)

    header_diffs = {
        k: {"orig": fo.get(k), "check": fc.get(k)}
        for k in HEADER_FIELDS
        if fo.get(k) != fc.get(k)
    }
    header_equal = {
        k: fo.get(k)
        for k in HEADER_FIELDS
        if fo.get(k) == fc.get(k) and fo.get(k) is not None
    }

    # Compare usages exactly
    imports_o = [(i["module"], i["hash"]) for i in uo["imports"]]
    imports_c = [(i["module"], i["hash"]) for i in uc["imports"]]
    usage_imports_equal = imports_o == imports_c
    usage_deps_equal = uo["addDependentFile"] == uc["addDependentFile"]
    differing_imports = []
    for a, b in zip(imports_o, imports_c):
        if a != b:
            differing_imports.append({"orig": a, "check": b})
    if len(imports_o) != len(imports_c):
        differing_imports.append(
            {"orig_len": len(imports_o), "check_len": len(imports_c)}
        )

    # Map every import (even if equal) to dependency .hi
    dep_maps = []
    for im in uo["imports"]:
        dep_maps.append(analyze_dependency(im["module"], im["hash"]))

    # Which preferred deps have any header drift?
    deps_with_header_drift = []
    deps_raw_equal = []
    deps_usage_hash_field_match = []
    for dm in dep_maps:
        pref = dm["preferred_hi_rel"]
        cand = next((c for c in dm["candidates"] if c.get("hi_rel") == pref), None)
        if not cand:
            continue
        deps_raw_equal.append(
            {"module": dm["module"], "hi_rel": pref, "raw_hi_equal": cand.get("raw_hi_equal")}
        )
        deps_usage_hash_field_match.append(
            {
                "module": dm["module"],
                "usage_hash": dm["usage_hash"],
                "matches_orig": cand.get("usage_hash_matches_fields_orig"),
                "matches_check": cand.get("usage_hash_matches_fields_check"),
                "hi_rel": pref,
            }
        )
        if cand.get("header_field_diffs"):
            deps_with_header_drift.append(
                {
                    "module": dm["module"],
                    "hi_rel": pref,
                    "header_field_diffs": cand["header_field_diffs"],
                    "raw_hi_equal": cand.get("raw_hi_equal"),
                }
            )

    # Transitive first-divergence from drifted deps, or from all imports if none drifted
    seed = [d["module"] for d in deps_with_header_drift] or [
        im["module"] for im in uo["imports"]
    ]
    # If no import header drift, transitive from imports should show all equal at depth 0
    # of the import modules themselves — run on import modules as seeds for evidence
    transitive = transitive_first_divergence(
        [im["module"] for im in uo["imports"]], max_depth=1
    )

    body_diff = first_line_diff(to, tc)

    # Classification (labels careful)
    classification = {
        "usage_import_hashes_equal_baseline_vs_check": usage_imports_equal,
        "addDependentFile_equal": usage_deps_equal,
        "any_preferred_dep_header_field_diff": bool(deps_with_header_drift),
        "paths_header_fields_that_differ": sorted(header_diffs.keys()),
        "paths_header_fields_that_match": sorted(header_equal.keys()),
    }
    if usage_imports_equal and not deps_with_header_drift:
        classification["verdict_label"] = "INFERENCE"
        classification["verdict"] = (
            "Paths_* src/ABI/interface drift is NOT explained by differing "
            "recorded usage/import hashes or by header-field drift in the "
            "preferred dependency .hi files those hashes map to. Remaining "
            "hypothesis: local session / non-usage state contributing to "
            "src hash and ABI/interface hash (field meanings not assumed)."
        )
        classification["inherited_from_dependency_interface_hashes"] = False
        classification["consistent_with_local_session_state"] = True
    elif usage_imports_equal and deps_with_header_drift:
        classification["verdict_label"] = "INFERENCE"
        classification["verdict"] = (
            "Usage/import hash tokens are equal, but some preferred dependency "
            ".hi header fields differ. Recorded usage hashes did not change; "
            "inheritance via usage section is not observed. Dependency drift "
            "exists but is not reflected in Paths usages tokens."
        )
        classification["inherited_from_dependency_interface_hashes"] = False
        classification["dependency_header_drift_present"] = True
        classification["consistent_with_local_session_state"] = True
    elif differing_imports:
        classification["verdict_label"] = "INFERENCE"
        classification["verdict"] = (
            "Differing usage/import hashes observed; map to dependency .hi "
            "fields below. May indicate inheritance from dependency interfaces."
        )
        classification["inherited_from_dependency_interface_hashes"] = True
        classification["consistent_with_local_session_state"] = False
    else:
        classification["verdict_label"] = "INFERENCE"
        classification["verdict"] = "Incomplete classification."
        classification["inherited_from_dependency_interface_hashes"] = None

    return {
        "id": tgt["id"],
        "hi_rel": tgt["hi_rel"],
        "show_iface_rc": {"orig": rc_o, "check": rc_c},
        "raw_hi_sha256": {
            "orig": sha256_file(ORIG / tgt["hi_rel"]),
            "check": sha256_file(CHECK / tgt["hi_rel"]),
        },
        "header_fields_orig": fo,
        "header_fields_check": fc,
        "header_field_diffs": header_diffs,
        "header_fields_equal": header_equal,
        "usages_orig": uo,
        "usages_check": uc,
        "usage_imports_equal": usage_imports_equal,
        "usage_addDependentFile_equal": usage_deps_equal,
        "differing_imports": differing_imports,
        "dep_sections_orig": do,
        "dep_sections_check": dc,
        "dep_sections_equal": do == dc,
        "first_norm_line_diff": body_diff,
        "dependency_maps": dep_maps,
        "deps_raw_equal": deps_raw_equal,
        "deps_usage_hash_field_match": deps_usage_hash_field_match,
        "deps_with_header_drift": deps_with_header_drift,
        "transitive_from_imports_depth1": transitive,
        "classification": classification,
        "header_excerpt_orig": "\n".join(to.splitlines()[7:35]),
        "header_excerpt_check": "\n".join(tc.splitlines()[7:35]),
    }


def main() -> None:
    t0 = time.time()
    OUT.mkdir(parents=True, exist_ok=True)
    results = []
    for tgt in TARGETS:
        print(f"analyzing {tgt['id']}...", flush=True)
        row = analyze_target(tgt)
        results.append(row)
        (OUT / f"{tgt['id']}-d5.json").write_text(
            json.dumps(row, indent=2) + "\n", encoding="utf-8"
        )

    facts = []
    for r in results:
        facts.append(
            f"FACT: {r['id']} header diffs: {sorted(r['header_field_diffs'].keys())}; "
            f"equal fields include: {sorted(r['header_fields_equal'].keys())}."
        )
        facts.append(
            f"FACT: {r['id']} usage import module+hash list equal={r['usage_imports_equal']}; "
            f"addDependentFile equal={r['usage_addDependentFile_equal']}."
        )
        facts.append(
            f"FACT: {r['id']} preferred deps with header-field drift: "
            f"{[d['module'] for d in r['deps_with_header_drift']]}."
        )
        # usage hash field match observation
        matches = r["deps_usage_hash_field_match"]
        match_summary = {
            m["module"]: m["matches_orig"] for m in matches
        }
        facts.append(
            f"FACT: {r['id']} usage-hash observed field matches on preferred .hi (orig): "
            f"{match_summary}."
        )
        facts.append(
            f"INFERENCE ({r['classification']['verdict_label']}): {r['classification']['verdict']}"
        )

    summary = {
        "schema_version": 1,
        "kind": "host-measurement",
        "not_an_oracle": True,
        "diagnostic": "D5",
        "wall_seconds": round(time.time() - t0, 3),
        "baseline_out": str(ORIG),
        "check_out": str(CHECK),
        "method": (
            "Fresh ghc --show-iface on lib Paths_*.hi and dependency .hi; "
            "normalize store/nonce paths; compare header fields and usages; "
            "map each usage hash to observed-equal fields on candidate dependency .hi; "
            "no assumed field semantics."
        ),
        "facts": facts,
        "targets": [
            {
                "id": r["id"],
                "usage_imports_equal": r["usage_imports_equal"],
                "header_diffs": r["header_field_diffs"],
                "deps_with_header_drift": [
                    d["module"] for d in r["deps_with_header_drift"]
                ],
                "inherited_from_dependency_interface_hashes": r["classification"].get(
                    "inherited_from_dependency_interface_hashes"
                ),
                "consistent_with_local_session_state": r["classification"].get(
                    "consistent_with_local_session_state"
                ),
                "first_norm_line_diff": r["first_norm_line_diff"],
                "transitive_first_divergence_min_depth": r[
                    "transitive_from_imports_depth1"
                ].get("first_divergence_min_depth"),
                "transitive_first_divergences": [
                    {
                        "module": d["module"],
                        "hi_rel": d.get("hi_rel"),
                        "diffs": list(d.get("header_field_diffs", {}).keys()),
                    }
                    for d in r["transitive_from_imports_depth1"].get(
                        "first_divergences_at_min_depth", []
                    )
                ],
            }
            for r in results
        ],
        "gates_reminder": {
            "fix_permitted": False,
            "retry_permitted": False,
            "wire20_permitted": False,
            "ac6": False,
        },
        "falsifiable_next_candidates": [
            "D6: isolate which non-usage Self-Recomp / fingerprint inputs can change "
            "src hash with identical usages and identical source bytes (read-only "
            "GHC docs/source citation + preserved .hi binary field offsets) — still "
            "no recipe fix.",
            "Compile-time argv capture remains review-gated; not authorized by D5.",
        ],
    }
    (OUT / "d5-summary.json").write_text(
        json.dumps(summary, indent=2) + "\n", encoding="utf-8"
    )
    print(json.dumps({"ok": True, "out": str(OUT), "wall_s": summary["wall_seconds"]}))


if __name__ == "__main__":
    main()
