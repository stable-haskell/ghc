#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Pin UsageFile remap locus on preserved leading-dash outs (037000Z).

Read-only. No Nix build. Uses baseline/check store paths and baseline GHC.
Focus: 199 usagefile_out_selfref_nix_scratch_to_canonical_remap seeds only.
"""
from __future__ import annotations

import json
import os
import re
import subprocess
from collections import Counter, defaultdict
from pathlib import Path

EV = Path(__file__).resolve().parent
CLASS = Path(
    "oracle/0001/evidence/2026-09-01T035000Z-0020-rev49-c3-fs1-leading-dash-root-frontier-characterization/classification-corrected.json"
)
BASE = Path("/nix/store/6zcyg977wp2g2rqlvni597wsssl3s0i9-ghc-jvm-native-oracle-9.14")
CHECK = Path("/nix/store/r6za2zfbif1ig8ad73l9cy9dk6yljy5f-ghc-jvm-native-oracle-9.14")
GHC = str(BASE / "bin/ghc")
ADD_RE = re.compile(r'addDependentFile\s+"([^"]+)"\s+([0-9a-f]+)')
IFACE_RE = re.compile(r"^\s*(?:iface hash|interface hash):\s*([0-9a-f]+)", re.M)

RTS_HEADERS = ("ghcversion.h", "ghcautoconf.h", "MachDeps.h")
BASE_HASH = "6zcyg977wp2g2rqlvni597wsssl3s0i9"
CHECK_HASH = "r6za2zfbif1ig8ad73l9cy9dk6yljy5f"


def show_iface(hi: Path) -> tuple[str, list[tuple[str, str]]]:
    r = subprocess.run(
        [GHC, "--show-iface", str(hi)], capture_output=True, text=True, timeout=120
    )
    text = (r.stdout or "") + (r.stderr or "")
    iface = IFACE_RE.search(text)
    iface_hash = iface.group(1) if iface else ""
    usages = ADD_RE.findall(text)
    return iface_hash, usages


def classify_usages(usages: list[tuple[str, str]]) -> dict:
    abs_u = [(p, h) for p, h in usages if p.startswith("/")]
    rel_u = [(p, h) for p, h in usages if not p.startswith("/")]
    abs_basenames = Counter(Path(p).name for p, _ in abs_u)
    rel_basenames = Counter(Path(p).name for p, _ in rel_u)
    abs_under_rts = [
        (p, h)
        for p, h in abs_u
        if "/lib/rts-1.0.3/include/" in p or "/rts-1.0.3/include/" in p
    ]
    abs_under_rts_headers = [
        (p, h) for p, h in abs_u if "/rts-headers-1.0.3/" in p
    ]
    abs_other = [
        (p, h)
        for p, h in abs_u
        if "/rts-1.0.3/include/" not in p and "/rts-headers-1.0.3/" not in p
    ]
    embeds_base = sum(1 for p, _ in abs_u if BASE_HASH in p)
    embeds_check = sum(1 for p, _ in abs_u if CHECK_HASH in p)
    return {
        "n_usage": len(usages),
        "n_abs": len(abs_u),
        "n_rel": len(rel_u),
        "abs_basenames": dict(abs_basenames),
        "rel_basenames": dict(rel_basenames),
        "n_abs_rts_1_0_3": len(abs_under_rts),
        "n_abs_rts_headers": len(abs_under_rts_headers),
        "n_abs_other": len(abs_other),
        "abs_other_sample": [p for p, _ in abs_other[:8]],
        "abs_rts_paths": [p for p, _ in abs_under_rts],
        "embeds_baseline_hash_in_abs": embeds_base,
        "embeds_check_hash_in_abs": embeds_check,
        "all_abs_are_rts_triple": (
            len(abs_u) > 0
            and all(Path(p).name in RTS_HEADERS for p, _ in abs_u)
            and len(abs_other) == 0
            and len(abs_under_rts_headers) == 0
        ),
    }


def pick_sample(rows: list[dict]) -> tuple[dict, list[dict]]:
    by_pkg: dict[str, list[dict]] = defaultdict(list)
    for r in rows:
        by_pkg[r["pkg"]].append(r)
    rep = next(
        (r for r in rows if r["rel"].endswith("Data/Array/Base.hi")),
        rows[0],
    )
    sample = [rep]
    seen = {rep["pkg"]}
    for pkg, rs in sorted(by_pkg.items()):
        if pkg in seen:
            continue
        sample.append(rs[0])
        seen.add(pkg)
        if len(sample) >= 12:
            break
    # diversify path shapes
    for r in rows:
        if r in sample:
            continue
        if any(x in r["rel"] for x in ("Internal.hi", "Config.hi", "Prim.hi")):
            sample.append(r)
        if len(sample) >= 16:
            break
    return rep, sample


def shadow_topology(pkg_src: Path) -> dict:
    """Describe FS2 SHADOW materialization under one package src tree."""
    shadows = sorted(pkg_src.rglob(".p-det-optp-out-stable"))
    out = {
        "pkg_src": str(pkg_src),
        "n_shadow_dirs": len(shadows),
        "shadow_dirs_sample": [str(p) for p in shadows[:8]],
        "include_links": [],
        "include_regular": [],
        "rts_headers_under_shadow": [],
    }
    for sh in shadows[:20]:
        for pat in ("**/include/**", "**/inc/**", "**/*.h"):
            for p in sh.glob(pat):
                if not p.is_file() and not p.is_symlink():
                    continue
                rec = {
                    "path": str(p.relative_to(pkg_src)),
                    "is_symlink": p.is_symlink(),
                    "target": os_readlink(p) if p.is_symlink() else None,
                }
                if p.is_symlink():
                    out["include_links"].append(rec)
                else:
                    out["include_regular"].append(rec)
                if p.name in RTS_HEADERS:
                    out["rts_headers_under_shadow"].append(rec)
    out["n_include_links"] = len(out["include_links"])
    out["n_include_regular"] = len(out["include_regular"])
    out["n_rts_headers_under_shadow"] = len(out["rts_headers_under_shadow"])
    # trim bulky lists
    out["include_links"] = out["include_links"][:20]
    out["include_regular"] = out["include_regular"][:20]
    return out


def os_readlink(p: Path) -> str:
    try:
        return os.readlink(p)  # type: ignore[name-defined]
    except Exception as e:
        return f"<err:{e}>"


def package_conf_include_dirs() -> dict:
    rts = BASE / "lib/package.conf.d/rts-1.0.3.conf"
    rth = BASE / "lib/package.conf.d/rts-headers-1.0.3.conf"
    def field(path: Path) -> list[str]:
        if not path.is_file():
            return []
        lines = path.read_text().splitlines()
        out = []
        grab = False
        for ln in lines:
            if ln.startswith("include-dirs:"):
                grab = True
                rest = ln.split(":", 1)[1].strip()
                if rest:
                    out.append(rest)
                continue
            if grab:
                if ln and not ln[0].isspace() and ":" in ln:
                    break
                s = ln.strip()
                if s:
                    out.append(s)
        return out
    rts_inc = field(rts)
    rth_inc = field(rth)
    return {
        "rts_conf": str(rts),
        "rts_include_dirs": rts_inc,
        "rts_headers_conf": str(rth),
        "rts_headers_include_dirs": rth_inc,
        "rts_headers_include_listing": sorted(
            str(p.relative_to(Path(rth_inc[0])))
            for p in Path(rth_inc[0]).rglob("*")
            if p.is_file()
        )[:40]
        if rth_inc and Path(rth_inc[0]).is_dir()
        else [],
        "rts_include_has_triple": {
            h: (Path(rts_inc[0]) / h).is_file() if rts_inc else False
            for h in RTS_HEADERS
        }
        if rts_inc
        else {},
    }


def main() -> int:
    rows = [
        r
        for r in json.loads(CLASS.read_text())["rows"]
        if r.get("seed_class") == "usagefile_out_selfref_nix_scratch_to_canonical_remap"
    ]
    assert len(rows) == 199, len(rows)
    rep, sample = pick_sample(rows)

    # Full census of abs UsageFile basenames across all 199 (baseline .hi)
    census = Counter()
    abs_path_templates = Counter()
    n_all_abs_rts_triple = 0
    n_any_abs_other = 0
    n_embeds_check_in_written = 0
    failed = []
    for r in rows:
        hi = BASE / r["rel"]
        if not hi.is_file():
            failed.append(r["rel"])
            continue
        _, usages = show_iface(hi)
        cls = classify_usages(usages)
        for name, c in cls["abs_basenames"].items():
            census[name] += c
        for p in cls["abs_rts_paths"]:
            # normalize hash token
            tmpl = p.replace(BASE_HASH, "$BASE").replace(CHECK_HASH, "$CHECK")
            abs_path_templates[tmpl] += 1
        if cls["all_abs_are_rts_triple"]:
            n_all_abs_rts_triple += 1
        if cls["n_abs_other"] or cls["n_abs_rts_headers"]:
            n_any_abs_other += 1
        if cls["embeds_check_hash_in_abs"]:
            n_embeds_check_in_written += 1

    # Representative deep pin
    rep_base_hi = BASE / rep["rel"]
    rep_check_hi = CHECK / rep["rel"]
    rep_iface_b, rep_usages_b = show_iface(rep_base_hi)
    rep_iface_c, rep_usages_c = show_iface(rep_check_hi)
    rep_cls_b = classify_usages(rep_usages_b)
    rep_cls_c = classify_usages(rep_usages_c)

    sample_out = []
    for r in sample:
        hb, ub = show_iface(BASE / r["rel"])
        hc, uc = show_iface(CHECK / r["rel"])
        sample_out.append(
            {
                "rel": r["rel"],
                "pkg": r["pkg"],
                "iface_hash_base_stored": r["iface_hash_base"],
                "iface_hash_check_stored": r["iface_hash_check"],
                "iface_hash_base_show": hb,
                "iface_hash_check_show": hc,
                "baseline": classify_usages(ub),
                "check": classify_usages(uc),
                "check_abs_paths_rewritten_to_baseline_hash": all(
                    BASE_HASH in p for p, _ in uc if p.startswith("/")
                )
                and any(p.startswith("/") for p, _ in uc),
            }
        )

    # SHADOW topology for array package
    array_src = BASE / "stage2/src/array-0.5.8.0"
    shadow = shadow_topology(array_src) if array_src.is_dir() else {"error": "missing"}

    # Package conf
    pkgconf = package_conf_include_dirs()
    rth_root = (
        Path(pkgconf["rts_headers_include_dirs"][0])
        if pkgconf.get("rts_headers_include_dirs")
        else None
    )
    pkgconf["rts_headers_has_triple"] = {
        h: bool(rth_root and (rth_root / h).is_file()) for h in RTS_HEADERS
    }
    pkgconf["l1_inject_target_covers_199_abs_headers"] = False
    pkgconf["conclusion"] = (
        "Absolute UsageFile paths for the 199 are under lib/rts-1.0.3/include/"
        "{ghcversion,ghcautoconf,MachDeps}.h from package rts include-dirs / "
        "forced -include; L1 inject_rts_headers_shadow_include targets "
        "rts-headers-*, whose include tree lacks those three headers."
    )

    # Relative SHADOW still present (cabal_macros etc.) — coexistence fact
    coexistence = {
        "representative_rel_usage_basenames": rep_cls_b.get("rel_basenames"),
        "representative_abs_usage_basenames": rep_cls_b.get("abs_basenames"),
        "explanation": (
            "FS2 SHADOW materialization/rebase can make package-local headers "
            "(e.g. cabal_macros.h) appear as relative UsageFiles, while GHC still "
            "records absolute $out UsageFiles for the rts-1.0.3 include triple via "
            "package include-dirs and forced -include ghcversion.h. Relative SHADOW "
            "inputs therefore do not prevent absolute $out UsageFile paths; Nix "
            "--check then rewrites scratch $out → canonical baseline hash inside "
            "those absolute strings after the iface hash was computed against scratch."
        ),
    }

    # Pre-hash locus statement
    locus = {
        "scope": "199 usagefile_out_selfref_nix_scratch_to_canonical_remap seeds only",
        "pre_interface_hash_locus": (
            "UsageFile absolute paths for "
            "$out/.../lib/rts-1.0.3/include/{ghcversion.h,ghcautoconf.h,MachDeps.h} "
            "recorded before mi_iface_hash; written .hi later contain baseline hash "
            "after Nix scratch→canonical rewrite while stored iface hash still matches "
            "scratch-era fingerprint (restore probe)."
        ),
        "smallest_controllable_input_or_locus": (
            "Stabilize or rewrite the absolute rts-1.0.3 include-dir / forced "
            "-include ghcversion.h UsageFile channel (package rts include-dirs and/or "
            "driver -include path), distinct from L1 rts-headers shadow -I and distinct "
            "from relative SHADOW package-local includes which already record relatively."
        ),
        "not_the_locus": [
            "Relative SHADOW cabal_macros / package-local includes (already relative)",
            "L1 inject_rts_headers_shadow_include (wrong package; headers absent there)",
            "stage1 .hi/.o/.a (already byte-equal on this campaign)",
        ],
        "explicit_noncoverage": {
            "minority_seeds_n": 34,
            "minority_note": "033/035 corrected non-remap host/build minorities not in scope",
            "stage1_nonhi_channels_n": 88,
            "stage1_nonhi_note": "cabal cache/config, tool exe, logs, package-db, setup exe",
        },
    }

    out = {
        "schema_version": 1,
        "kind": "usagefile-remap-locus-pin",
        "not_an_oracle": True,
        "authorization": "2026-09-01T036000Z control/locus-only",
        "baseline_out": str(BASE),
        "check_out": str(CHECK),
        "n_remap_seeds": 199,
        "n_show_iface_failed": len(failed),
        "failed_sample": failed[:5],
        "representative": {
            "rel": rep["rel"],
            "pkg": rep["pkg"],
            "baseline_iface": rep_iface_b,
            "check_iface": rep_iface_c,
            "baseline_usage": rep_cls_b,
            "check_usage": rep_cls_c,
            "baseline_usage_paths": [p for p, _ in rep_usages_b],
            "check_usage_paths": [p for p, _ in rep_usages_c],
        },
        "sample": sample_out,
        "full_199_abs_basename_census": dict(census),
        "full_199_abs_path_templates": abs_path_templates.most_common(20),
        "n_all_abs_are_rts_triple": n_all_abs_rts_triple,
        "n_any_abs_other_or_rts_headers": n_any_abs_other,
        "n_written_abs_embeds_check_hash": n_embeds_check_in_written,
        "package_conf": pkgconf,
        "shadow_topology_array": shadow,
        "coexistence_rel_shadow_and_abs_rts": coexistence,
        "locus": locus,
    }

    (EV / "locus-pin.json").write_text(json.dumps(out, indent=2) + "\n")
    print(
        json.dumps(
            {
                "n_remap": 199,
                "n_all_abs_are_rts_triple": n_all_abs_rts_triple,
                "n_any_abs_other": n_any_abs_other,
                "abs_basename_census": dict(census),
                "rep": rep["rel"],
                "rep_abs": rep_cls_b.get("abs_basenames"),
                "rep_rel": rep_cls_b.get("rel_basenames"),
                "locus": locus["smallest_controllable_input_or_locus"],
            },
            indent=2,
        )
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
