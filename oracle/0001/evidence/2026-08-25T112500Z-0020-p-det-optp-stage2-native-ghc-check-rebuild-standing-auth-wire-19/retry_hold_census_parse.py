#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Retry wire-19 census parse failures with alternate matching compiler."""
from __future__ import annotations

import importlib.util
import json
from collections import Counter, defaultdict
from concurrent.futures import ProcessPoolExecutor, as_completed
from pathlib import Path

EV = Path(__file__).resolve().parent
OUT = EV / "forensics/census-hold"
ORIG = Path("/nix/store/1jsdhs6s2wzq7ip8j4qc8ka66ahh39vy-ghc-jvm-native-oracle-9.14")
CHECK = Path("/nix/store/vpfkzw57j6m2diqwrziyjzgwqyn08f0b-ghc-jvm-native-oracle-9.14")
GHC914 = str(ORIG / "bin/ghc")
GHC984 = "/nix/store/fddf91s2rq2bgwyrg0kp5phv0xhcbqkz-ghc-9.8.4/bin/ghc"

spec = importlib.util.spec_from_file_location("census", EV / "run_hold_census.py")
mod = importlib.util.module_from_spec(spec)
assert spec.loader is not None
spec.loader.exec_module(mod)


def retry_one(rel: str) -> dict | None:
    for ghc, fam in ((GHC984, "9.8.4"), (GHC914, "9.14")):
        orig = ORIG / rel
        check = CHECK / rel
        to, ok_o, vo = mod.show_iface(ghc, orig)
        tc, ok_c, vc = mod.show_iface(ghc, check)
        if not (ok_o and ok_c):
            continue
        fo, fc = mod.parse_fields(to), mod.parse_fields(tc)
        cls = mod.classify_pair(fo, fc)
        rec = {
            "path": rel,
            "compiler_family": fam,
            "compiler": ghc,
            "location": mod.location_bucket(rel),
            "is_paths_star": Path(rel).name.startswith("Paths_"),
            "raw_sha256_orig": mod.sha256_file(orig),
            "raw_sha256_check": mod.sha256_file(check),
            "size_orig": orig.stat().st_size,
            "size_check": check.stat().st_size,
            "first_diff_offset": mod.first_diff_offset(orig, check),
            "parse_ok_orig": True,
            "parse_ok_check": True,
            "parse_ok": True,
            "version_got_orig": vo,
            "version_got_check": vc,
            "fields_orig": fo,
            "fields_check": fc,
            "parse_status": "ok",
            "semantic_equality_claimable": True,
            "retry_compiler": True,
        }
        rec.update(cls)
        return rec
    return None


def main() -> int:
    rows: list[dict] = []
    failed: list[dict] = []
    with (OUT / "hi-census.ndjson").open() as f:
        for line in f:
            r = json.loads(line)
            (rows if r.get("parse_ok") else failed).append(r)

    updated = 0
    still: list[dict] = []
    with ProcessPoolExecutor(max_workers=8) as ex:
        futs = {ex.submit(retry_one, r["path"]): r for r in failed}
        for fut in as_completed(futs):
            old = futs[fut]
            rec = fut.result()
            if rec is None:
                still.append(old)
            else:
                rows.append(rec)
                updated += 1

    rows.extend(still)
    rows.sort(key=lambda r: r["path"])
    with (OUT / "hi-census.ndjson").open("w", encoding="utf-8") as f:
        for r in rows:
            f.write(json.dumps(r, sort_keys=True) + "\n")

    n = len(rows)
    parse_ok = [r for r in rows if r.get("parse_ok")]
    parse_fail = [r for r in rows if not r.get("parse_ok")]
    primary = Counter(r.get("primary") for r in rows)
    labels: Counter = Counter()
    for r in rows:
        for lab in r.get("labels") or []:
            labels[lab] += 1
    loc = Counter(r.get("location") for r in rows)
    loc_primary: dict = defaultdict(Counter)
    for r in rows:
        loc_primary[r.get("location", "?")][r.get("primary", "?")] += 1
    paths = [r for r in rows if r.get("is_paths_star")]
    paths_primary = Counter(r.get("primary") for r in paths)
    offset13 = sum(1 for r in rows if r.get("first_diff_offset") == 13)
    size_differ = sum(1 for r in rows if r.get("size_orig") != r.get("size_check"))

    census = {
        "schema_version": 1,
        "kind": "host-measurement",
        "not_an_oracle": True,
        "wire": 19,
        "hold": "220000Z-adversarial-review",
        "w19_adv_p0_01_correction": (
            "Version-mismatch or parse-failure show-iface text is never "
            "treated as parsed semantic equality. Only parse_ok pairs enter "
            "semantic class rates."
        ),
        "compilers": {
            "ghc_9_14": GHC914,
            "ghc_9_8_4": GHC984,
            "selection": "heuristic then alternate-compiler retry on failure",
            "retry_recovered": updated,
        },
        "population": {
            "changed_hi_dyn_hi": n,
            "dyn_hi": sum(1 for r in rows if r["path"].endswith(".dyn_hi")),
            "parse_ok": len(parse_ok),
            "parse_failed_excluded": len(parse_fail),
            "parse_ok_rate": len(parse_ok) / n if n else 0,
            "first_diff_offset_13": offset13,
            "first_diff_offset_13_rate_of_all": offset13 / n if n else 0,
            "size_differ": size_differ,
        },
        "primary_class_counts": dict(primary),
        "primary_class_rates_of_all": {k: v / n for k, v in primary.items()},
        "primary_class_rates_of_parse_ok": {
            k: sum(1 for r in parse_ok if r.get("primary") == k) / len(parse_ok)
            for k in sorted({r.get("primary") for r in parse_ok})
        }
        if parse_ok
        else {},
        "label_counts": dict(labels),
        "label_rates_of_parse_ok": {
            k: labels[k] / len(parse_ok) for k in labels if parse_ok
        },
        "by_location": dict(loc),
        "primary_by_location": {k: dict(v) for k, v in loc_primary.items()},
        "paths_star": {
            "count": len(paths),
            "primary_counts": dict(paths_primary),
            "paths": [r["path"] for r in paths],
        },
        "interface_hash_only_count": sum(
            1 for r in parse_ok if r.get("primary") == "interface_hash_only"
        ),
        "raw_only_layout_count": sum(
            1 for r in parse_ok if r.get("primary") == "raw_only_layout"
        ),
        "ac6": False,
        "fix_permitted": False,
    }
    (OUT / "hi-census-summary.json").write_text(
        json.dumps(census, indent=2) + "\n", encoding="utf-8"
    )
    lines = [
        "# Wire-19 .hi population census (hold)",
        "",
        f"Population: **{n}** differing `.hi`/`.dyn_hi` (dyn_hi="
        f"{census['population']['dyn_hi']}).",
        f"Parse OK: **{len(parse_ok)}** ({100 * len(parse_ok) / n:.2f}%). "
        f"Parse failed/excluded: **{len(parse_fail)}** "
        f"(retry recovered {updated}).",
        "",
        "## W19-ADV-P0-01 correction",
        "",
        census["w19_adv_p0_01_correction"],
        "",
        "## Primary class rates (all files)",
        "",
        "| class | count | rate |",
        "|---|---:|---:|",
    ]
    for k, v in primary.most_common():
        lines.append(f"| `{k}` | {v} | {v / n:.4f} |")
    lines += [
        "",
        "## Primary class rates (parse_ok only)",
        "",
        "| class | count | rate |",
        "|---|---:|---:|",
    ]
    pok = Counter(r.get("primary") for r in parse_ok)
    for k, v in pok.most_common():
        lines.append(f"| `{k}` | {v} | {v / len(parse_ok):.4f} |")
    (OUT / "hi-census-rates.md").write_text("\n".join(lines) + "\n", encoding="utf-8")
    print(
        json.dumps(
            {
                "primary": dict(primary),
                "parse_ok": len(parse_ok),
                "fail": len(parse_fail),
                "recovered": updated,
            },
            indent=2,
        )
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
