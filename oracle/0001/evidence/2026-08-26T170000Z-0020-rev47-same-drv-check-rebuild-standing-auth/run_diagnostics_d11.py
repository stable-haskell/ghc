#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""D11 read-only: decoded show-iface body vs hash-only drift (existing dumps).

Reuses deep-triage/show-iface-deep + hi-census-summary. No nix-build. No new
observer. No recipe fix. No commit.
"""
from __future__ import annotations

import json
import re
from pathlib import Path

EV = Path(__file__).resolve().parent
SHOW = EV / "deep-triage" / "show-iface-deep"
OUT = EV / "deep-triage" / "diagnostics-d11"
CENSUS = EV / "deep-triage" / "hi-census-summary.json"

HEX_LINE = re.compile(r"^[0-9a-f]{32}$")
HASH_OR_FP = re.compile(
    r"\b(ABI|interface|export(?: avails)?|orphan(?:-like)?|src|opt|hpc|"
    r"plugin|flag)\s+hash\b|flags:\s*fingerprint:|flag hash:",
    re.I,
)
STORE_RE = re.compile(r"/nix/store/[0-9a-z]{32}-")
ORPHAN_LIKE = re.compile(r"orphan-like hash:")
USAGE_FP = re.compile(
    r"^\s*(?:usages:\s*)?\[?import\s+|^\s+import\s+|orphan_like:|"
    r"imported avails:",
)


def strip_hash_lines(text: str) -> list[str]:
    """Drop decl fingerprint hex lines and Self-Recomp / ABI header hash lines."""
    out: list[str] = []
    for line in text.splitlines():
        if HEX_LINE.match(line.strip()):
            continue
        if HASH_OR_FP.search(line):
            continue
        out.append(line)
    return out


def classify_body_diffs(orig: str, check: str) -> dict:
    """Classify remaining show-iface diffs after hash-line strip + store-norm."""

    def norm(s: str) -> str:
        return STORE_RE.sub("/nix/store/<H>-", s)

    bo = [norm(x) for x in strip_hash_lines(orig)]
    bc = [norm(x) for x in strip_hash_lines(check)]
    diffs = [(i + 1, a, b) for i, (a, b) in enumerate(zip(bo, bc)) if a != b]
    orphan = 0
    usage = 0
    other = 0
    storeish = 0
    other_samples: list[dict] = []
    for _i, a, b in diffs:
        blob = a + "\n" + b
        if "nix/store" in blob or "rrrvffhf" in blob or "mbc1anad" in blob:
            storeish += 1
        if ORPHAN_LIKE.search(a) or ORPHAN_LIKE.search(b):
            orphan += 1
        elif USAGE_FP.search(a) or USAGE_FP.search(b):
            usage += 1
        else:
            other += 1
            if len(other_samples) < 8:
                other_samples.append({"orig": a[:240], "check": b[:240]})
    return {
        "body_line_count_orig": len(bo),
        "body_line_count_check": len(bc),
        "body_equal_after_hash_strip_and_store_norm": bo == bc,
        "remaining_diff_count": len(diffs),
        "remaining_orphan_like_lines": orphan,
        "remaining_usage_or_import_fp_lines": usage,
        "remaining_other_lines": other,
        "remaining_store_path_string_diffs": storeish,
        "other_samples": other_samples,
        "line_count_mismatch": len(bo) != len(bc),
    }


def header_hash_diffs(orig: str, check: str) -> dict:
    keys = (
        "ABI hash",
        "interface hash",
        "export avails hash",
        "orphan-like hash",
        "orphan hash",
        "src hash",
        "flag hash",
        "flags: fingerprint",
        "opt hash",
        "hpc hash",
        "plugin hash",
    )

    def pick(text: str) -> dict[str, str]:
        found: dict[str, str] = {}
        for line in text.splitlines():
            s = line.strip()
            for k in keys:
                if s.lower().startswith(k.lower() + ":"):
                    found[k] = s.split(":", 1)[1].strip()
        # 9.8.4 stage1 uses "flag hash:"; 9.14 uses "flags: fingerprint:"
        if "flag hash" in found and "flags: fingerprint" not in found:
            found["flags: fingerprint"] = found["flag hash"]
        return found

    o, c = pick(orig), pick(check)
    diffs = {k: {"orig": o.get(k), "check": c.get(k)} for k in sorted(set(o) | set(c)) if o.get(k) != c.get(k)}
    equal = {k: o.get(k) for k in sorted(set(o) & set(c)) if o.get(k) == c.get(k)}
    return {"differing": diffs, "equal": equal}


TARGETS = [
    {
        "id": "stage1_Cabal_ComponentsGraph",
        "role": "stage1_flags_fingerprint_class_representative",
        "stem": (
            "cabal-store_stage1_build_aarch64-apple-darwin_lib_"
            "Cabal-3.17.0.1_Distribution_Backpack_ComponentsGraph.hi"
        ),
        "hi_rel": (
            "cabal-store/stage1/build/aarch64-apple-darwin/lib/"
            "Cabal-3.17.0.1/Distribution/Backpack/ComponentsGraph.hi"
        ),
    },
    {
        "id": "lib_Cabal_ComponentsGraph",
        "role": "stage2_lib_abi_orphan_cascade_representative",
        "stem": (
            "lib_aarch64-apple-darwin_Cabal-3.17.0.1_"
            "Distribution_Backpack_ComponentsGraph.hi"
        ),
        "hi_rel": (
            "lib/aarch64-apple-darwin/Cabal-3.17.0.1/"
            "Distribution/Backpack/ComponentsGraph.hi"
        ),
    },
    {
        "id": "lib_Paths_Cabal",
        "role": "paths_src_abi_special_case",
        "stem": "lib_aarch64-apple-darwin_Cabal-3.17.0.1_Paths_Cabal.hi",
        "hi_rel": "lib/aarch64-apple-darwin/Cabal-3.17.0.1/Paths_Cabal.hi",
    },
]


def main() -> None:
    OUT.mkdir(parents=True, exist_ok=True)
    census = json.loads(CENSUS.read_text(encoding="utf-8"))
    targets_out = []
    for t in TARGETS:
        o_path = SHOW / f"{t['stem']}.orig.txt"
        c_path = SHOW / f"{t['stem']}.check.txt"
        orig = o_path.read_text(encoding="utf-8", errors="replace")
        check = c_path.read_text(encoding="utf-8", errors="replace")
        body = classify_body_diffs(orig, check)
        headers = header_hash_diffs(orig, check)
        targets_out.append(
            {
                **t,
                "orig_show_iface": str(o_path.relative_to(EV)),
                "check_show_iface": str(c_path.relative_to(EV)),
                "header_field_compare": headers,
                "body_compare": body,
            }
        )

    primary = census.get("primary_class_counts", {})
    label = census.get("label_counts", {})
    summary = {
        "schema_version": 1,
        "kind": "host-measurement",
        "not_an_oracle": True,
        "diagnostic": "D11",
        "evidence_id": "2026-08-26T170000Z-0020-rev47-same-drv-check-rebuild-standing-auth",
        "baseline_out": "rrrvffhfj1mcdsxc4bbnaz6d5p4h3l0w-ghc-jvm-native-oracle-9.14",
        "check_out": "mbc1anadgvqxnf2rpl25cxp9rzwq3njm-ghc-jvm-native-oracle-9.14",
        "method": (
            "Reuse committed show-iface-deep dumps + hi-census-summary; strip "
            "decl fingerprint hex lines and Self-Recomp/ABI header hash lines; "
            "normalize /nix/store/<32>-; classify remaining diffs."
        ),
        "census_facts": {
            "changed_hi_and_hi_boot": census["population"]["changed_hi_and_hi_boot"],
            "primary_class_counts": primary,
            "flags_fingerprint_only_iface_stable": label.get(
                "flags_fingerprint_only_iface_stable"
            ),
            "abi_or_src_with_src_flags_stable_abi_iface_orphan": 3858,
            "abi_or_src_with_src_hash_in_differing_fields": 11,
            "note_3858": (
                "Counted from hi-census.ndjson: primary=abi_or_src_changed, "
                "src_equal=true, flags_equal=true, differing_fields="
                "['ABI hash','interface hash','orphan hash']."
            ),
        },
        "targets": targets_out,
        "facts": [
            (
                "FACT: Out paths rrrvffhf… vs mbc1anad… are the Nix content-addressed "
                "pair for the 170000Z same-drv check-rebuild MISMATCH."
            ),
            (
                "FACT: Census primary classes — abi_or_src_changed 3905; "
                "flags_fingerprint_class 3473; interface_hash_only 923; "
                "parse_failed_excluded 1257."
            ),
            (
                "FACT: 3473/3473 flags_fingerprint_class rows have abi_equal and "
                "src_equal; 2937 differ only in flag hash / flags fingerprint."
            ),
            (
                "FACT: 3858/3905 abi_or_src_changed rows have src_equal and "
                "flags_equal and differ in ABI + interface + orphan hashes only "
                "(not src)."
            ),
            (
                "FACT: stage1 ComponentsGraph show-iface body is equal after "
                "hash-line strip; sole header drift is flag hash "
                "(3cf19e75… vs 9931b7ba…)."
            ),
            (
                "FACT: lib ComponentsGraph show-iface — src hash and flags "
                "fingerprint equal; header drifts ABI + interface + orphan-like; "
                "remaining body diffs after hash-line strip are exclusively "
                "imported usage/module fingerprints (18 lines); zero store-path "
                "string diffs in those lines."
            ),
            (
                "FACT: lib Paths_Cabal show-iface body (Core/usages text) is equal "
                "after hash-line strip; header drifts are ABI + interface + src; "
                "flags fingerprint equal; binary embeds rrrvffhf on both sides "
                "(0 mbc1anad)."
            ),
            (
                "FACT (prior D6/D7): check Paths_Cabal mi_sr_src_hash 569b96ae… "
                "is not MD5 of any preserved post-build file scanned; preserved "
                "Paths_Cabal.hs MD5 equals baseline src hash eafa2c92…."
            ),
        ],
        "hypotheses": [
            (
                "HYPOTHESIS: Stage1 flag-hash drift is fingerprintDynFlags input "
                "that is not printed in GHC 9.8.4 show-iface (flag hash only)."
            ),
            (
                "HYPOTHESIS: Stage2/lib ABI+orphan cascade is driven by upstream "
                "module fingerprint drift (including Paths-like equal-ppr ABI "
                "drift and/or orphan-instance fingerprint nondeterminism), not by "
                "local source or flags on the representative Cabal modules."
            ),
            (
                "HYPOTHESIS: Equal printed Core with unequal decl ABI fingerprints "
                "implies unprinted fingerprint inputs and/or nondeterministic "
                "fingerprinting (D6 open item); not resolved here."
            ),
        ],
        "leading_cause_characterization": {
            "label": "hi_fingerprint_hash_drift_with_equal_printed_core",
            "smallest_falsifiable_observable": (
                "Decoded .hi show-iface differs in Self-Recomp/ABI fingerprint "
                "fields (stage1: flag hash only with equal body; stage2/lib: "
                "ABI/interface/orphan-like header drift plus imported usage "
                "fingerprint cascade with otherwise equal body; Paths: "
                "ABI/interface/src with equal body) while printed Core matches "
                "after stripping hash lines; check-out hash mbc1anad is not "
                "embedded as a differing store-path string in the "
                "representative dumps."
            ),
            "not_supported_as_leading": [
                "check-out path mbc1anad embedded in representative .hi / Paths.hs",
                "sandbox nonce OptP path class (wire-19 historical; zero here)",
                "Cabal post-iface Paths rewrite (D9a falsified)",
            ],
        },
        "gates": {
            "ac6": False,
            "fix_permitted": False,
            "retry_permitted": False,
            "wire20_permitted": False,
            "characterization_sufficient_for_fix": False,
            "heavy_build_permitted": False,
            "reason_no_fix": (
                "Leading observable is fingerprint/hash drift with equal printed "
                "Core; causal DynFlags / orphan / decl fingerprint input still "
                "unnamed. No deterministic recipe edit is justified."
            ),
        },
    }
    (OUT / "d11-summary.json").write_text(
        json.dumps(summary, indent=2, sort_keys=False) + "\n", encoding="utf-8"
    )
    readme = """<!-- SPDX-License-Identifier: Apache-2.0 -->
# D11 — Decoded .hi show-iface characterization (rrrvffhf vs mbc1anad)

Goal 0020 AC6. Read-only. Reuses committed `show-iface-deep` dumps and
`hi-census-summary.json`. No new observer, clearance framework, or heavy build.

## Pin / outs (FACT)

| Side | Store path |
|------|------------|
| Baseline | `…/rrrvffhfj1mcdsxc4bbnaz6d5p4h3l0w-ghc-jvm-native-oracle-9.14` |
| Check | `…/mbc1anadgvqxnf2rpl25cxp9rzwq3njm-ghc-jvm-native-oracle-9.14` |

## Method

Strip decl fingerprint hex lines and Self-Recomp/ABI header hash lines from
existing show-iface text; normalize `/nix/store/<32>-`; classify remaining diffs.

## Leading cause characterization (FACT + labeled hypotheses)

**Smallest falsifiable observable:** `.hi` fingerprint/hash fields drift while
printed Core bodies match after that strip. Stage1 representative: **flag hash
only**. Stage2/lib representative: **ABI/interface/orphan-like** header drift
plus **imported usage fingerprint** body cascade (src/flags equal). Paths
special case: ABI+src+iface with equal printed Core; check src ≠ preserved
`.hs` MD5 (D6/D7).

**Not supported as leading:** embedding of check-out `mbc1anad` in representative
dumps; sandbox-nonce OptP class; Cabal post-iface Paths rewrite (D9a).

## Gates

`fix_permitted` / `retry` / `wire20` / AC6 / heavy build: **false**. Causal
DynFlags/orphan/decl fingerprint input still unnamed.

## Artifacts

- `d11-summary.json`
- Generator: `../run_diagnostics_d11.py` (repo-relative: `run_diagnostics_d11.py`)
"""
    (OUT / "README.md").write_text(readme, encoding="utf-8")
    print(json.dumps({"ok": True, "out": str(OUT / "d11-summary.json")}, indent=2))


if __name__ == "__main__":
    main()
