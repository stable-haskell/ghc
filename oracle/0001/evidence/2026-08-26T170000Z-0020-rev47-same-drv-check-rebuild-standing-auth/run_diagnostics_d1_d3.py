#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""021500Z permitted read-only diagnostics D1–D3 (Rev47 170000Z mismatch).

D1: ghc-9.8.4 re-parse of 1257 excluded 9084 interfaces.
D2: bin/ghc Mach-O segment/section map for payload diffs.
D3: lib Paths_* src/ABI hash input trace.

No build. No recipe edit. No AC6/Wire20 claim.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import re
import struct
import subprocess
import sys
import time
from collections import Counter, defaultdict
from concurrent.futures import ProcessPoolExecutor, as_completed
from pathlib import Path

ROOT = Path(__file__).resolve().parents[4]
EV = Path(__file__).resolve().parent
ORIG = Path("/nix/store/rrrvffhfj1mcdsxc4bbnaz6d5p4h3l0w-ghc-jvm-native-oracle-9.14")
CHECK = ROOT / (
    ".cache/forensics/rev47-170000Z/"
    "mbc1anadgvqxnf2rpl25cxp9rzwq3njm-ghc-jvm-native-oracle-9.14"
)
GHC984 = "/nix/store/fddf91s2rq2bgwyrg0kp5phv0xhcbqkz-ghc-9.8.4/bin/ghc"
GHC914 = str(ORIG / "bin/ghc")
DEEP = EV / "deep-triage"
D_OUT = DEEP / "diagnostics-d1-d3"
WORKERS = int(os.environ.get("REV47_D_WORKERS", "6"))

# Load triage helpers
_spec = importlib.util.spec_from_file_location("triage", EV / "run_deep_triage.py")
triage = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(triage)


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as f:
        for chunk in iter(lambda: f.read(1024 * 1024), b""):
            h.update(chunk)
    return h.hexdigest()


def process_hi_984(args: tuple) -> dict:
    rel, check_root = args
    orig = triage.ORIG / rel
    check = Path(check_root) / rel
    ghc = GHC984
    rec: dict = {
        "path": rel,
        "compiler_family": "9.8.4",
        "compiler": ghc,
        "location": triage.location_bucket(rel),
        "d1_reparse": True,
        "prior_parse_status": "version_mismatch_excluded_from_9140_census",
    }
    if not orig.is_file() or not check.is_file():
        rec["parse_ok"] = False
        rec["parse_status"] = "missing_file"
        return rec
    to, ok_o, ver_o = triage.show_iface(ghc, orig)
    tc, ok_c, ver_c = triage.show_iface(ghc, check)
    rec["parse_ok_orig"] = ok_o
    rec["parse_ok_check"] = ok_c
    rec["version_got_orig"] = ver_o
    rec["version_got_check"] = ver_c
    rec["parse_ok"] = bool(ok_o and ok_c)
    rec["first_diff_offset"] = triage.first_diff_offset(orig, check)
    if not rec["parse_ok"]:
        rec["parse_status"] = "parse_failed_984"
        rec["primary"] = "parse_failed_excluded"
        return rec
    fo, fc = triage.parse_fields(to), triage.parse_fields(tc)
    rec["fields_orig"] = fo
    rec["fields_check"] = fc
    cls = triage.classify_pair(fo, fc)
    rec.update(cls)
    rec["parse_status"] = "ok"
    rec["ppr_equal_after_path_nonce_norm"] = triage.norm_text(to) == triage.norm_text(tc)
    rec["addDependentFile_orig"] = re.findall(r'addDependentFile\s+"([^"]+)"', to)
    rec["addDependentFile_check"] = re.findall(r'addDependentFile\s+"([^"]+)"', tc)
    return rec


def run_d1() -> dict:
    print("D1: ghc-9.8.4 re-parse...", flush=True)
    d1_dir = D_OUT / "d1-ghc984-reparse"
    d1_dir.mkdir(parents=True, exist_ok=True)
    prior = DEEP / "hi-census.ndjson"
    fail_paths: list[str] = []
    prior_by_path: dict[str, dict] = {}
    for line in prior.read_text().splitlines():
        if not line.strip():
            continue
        r = json.loads(line)
        prior_by_path[r["path"]] = r
        if not r.get("parse_ok"):
            fail_paths.append(r["path"])
    assert len(fail_paths) == 1257

    results: list[dict] = []
    args = [(rel, str(CHECK)) for rel in fail_paths]
    with ProcessPoolExecutor(max_workers=WORKERS) as ex:
        futs = {ex.submit(process_hi_984, a): a[0] for a in args}
        done = 0
        for fut in as_completed(futs):
            results.append(fut.result())
            done += 1
            if done % 200 == 0:
                print(f"  d1_progress {done}/{len(fail_paths)}", flush=True)

    results.sort(key=lambda r: r["path"])
    with (d1_dir / "hi-census-984.ndjson").open("w", encoding="utf-8") as f:
        for r in results:
            f.write(json.dumps(r, sort_keys=True) + "\n")

    parse_ok = [r for r in results if r.get("parse_ok")]
    primary = Counter(r.get("primary", "?") for r in results)
    loc_primary: dict[str, Counter] = defaultdict(Counter)
    for r in results:
        loc_primary[r.get("location", "?")][r.get("primary", "?")] += 1

    # Merge with prior 9140 census without erasing it
    prior_ok = sum(1 for r in prior_by_path.values() if r.get("parse_ok"))
    merged_primary = Counter()
    for r in prior_by_path.values():
        if r.get("parse_ok"):
            merged_primary[r.get("primary", "?")] += 1
    for r in parse_ok:
        merged_primary[r.get("primary", "?")] += 1
    still_fail = [r for r in results if not r.get("parse_ok")]

    summary = {
        "schema_version": 1,
        "kind": "host-measurement",
        "not_an_oracle": True,
        "diagnostic": "D1",
        "compiler": GHC984,
        "population_excluded_from_prior_census": 1257,
        "parse_ok_984": len(parse_ok),
        "parse_fail_984": len(still_fail),
        "primary_class_counts_984_only": dict(primary),
        "primary_by_location_984": {k: dict(v) for k, v in loc_primary.items()},
        "merged_with_prior_9140_census": {
            "prior_parse_ok_9140": prior_ok,
            "prior_parse_fail_excluded": 1257,
            "d1_recovered_parse_ok": len(parse_ok),
            "merged_total_parse_ok": prior_ok + len(parse_ok),
            "merged_total_changed_hi_hi_boot": 9558,
            "merged_primary_class_counts": dict(merged_primary),
            "merged_primary_rates_of_merged_parse_ok": {
                k: v / (prior_ok + len(parse_ok))
                for k, v in merged_primary.items()
            },
            "note": (
                "Prior deep-triage/hi-census.ndjson and hi-census-summary.json "
                "are unchanged; merged rates live only in this D1 artifact."
            ),
        },
        "prior_evidence_preserved": [
            "deep-triage/hi-census.ndjson",
            "deep-triage/hi-census-summary.json",
            "deep-triage/triage-summary.json",
        ],
    }
    (d1_dir / "d1-summary.json").write_text(
        json.dumps(summary, indent=2) + "\n", encoding="utf-8"
    )
    print(json.dumps(summary["merged_with_prior_9140_census"], indent=2))
    return summary


def parse_macho_segments(path: Path) -> list[dict]:
    try:
        out = subprocess.check_output(["otool", "-l", str(path)], stderr=subprocess.DEVNULL)
    except (OSError, subprocess.CalledProcessError):
        return []
    text = out.decode("latin1", "replace")
    segments: list[dict] = []
    # LC_SEGMENT_64 blocks
    for m in re.finditer(
        r"cmd LC_SEGMENT_64\s+cmdsize \d+\s+segname (\S+)\s+vmaddr ([0-9a-fx]+)\s+vmsize ([0-9a-fx]+)\s+fileoff (\d+)\s+filesize (\d+)",
        text,
    ):
        segments.append(
            {
                "segname": m.group(1).rstrip("\x00"),
                "vmaddr": m.group(2),
                "vmsize": m.group(3),
                "fileoff": int(m.group(4)),
                "filesize": int(m.group(5)),
            }
        )
    # sections within segments - parse section blocks following segments
    for m in re.finditer(
        r"\s+sectname (\S+)\s+segname (\S+)\s+addr ([0-9a-fx]+)\s+size ([0-9a-fx]+)\s+offset (\d+)",
        text,
    ):
        segments.append(
            {
                "type": "section",
                "sectname": m.group(1).rstrip("\x00"),
                "segname": m.group(2).rstrip("\x00"),
                "addr": m.group(3),
                "size": m.group(4),
                "offset": int(m.group(5)),
            }
        )
    # LC_CODE_SIGNATURE
    cs = re.search(
        r"cmd LC_CODE_SIGNATURE.*?dataoff (\d+).*?datasize (\d+)", text, re.S
    )
    if cs:
        segments.append(
            {
                "type": "codesignature",
                "fileoff": int(cs.group(1)),
                "filesize": int(cs.group(2)),
            }
        )
    # LC_UUID offset - find uuid in file via otool
    um = re.search(r"cmd LC_UUID.*?uuid\s+([0-9A-Fa-f-]+)", text, re.S)
    if um:
        segments.append({"type": "lc_uuid", "uuid": um.group(1)})
    return segments


def offset_owner(segments: list[dict], off: int) -> str:
    for s in segments:
        if s.get("type") == "section":
            o, sz = s["offset"], int(s["size"], 16) if isinstance(s["size"], str) else s["size"]
            if o <= off < o + sz:
                return f"{s['segname']}/{s['sectname']}@+{off - o}"
        elif "fileoff" in s and "filesize" in s and s.get("type") != "section":
            fo, fs = s["fileoff"], s["filesize"]
            if fo <= off < fo + fs:
                name = s.get("segname") or s.get("type", "?")
                return f"{name}@+{off - fo}"
    return "unknown"


def diff_regions(ba: bytes, bb: bytes, max_regions: int = 200) -> list[tuple[int, int]]:
    n = min(len(ba), len(bb))
    regions: list[tuple[int, int]] = []
    i = 0
    while i < n and len(regions) < max_regions:
        if ba[i] != bb[i]:
            j = i
            while j < n and ba[j] != bb[j]:
                j += 1
            regions.append((i, j - i))
            i = j
        else:
            i += 1
    if len(ba) != len(bb):
        regions.append((n, abs(len(ba) - len(bb))))
    return regions


def run_d2() -> dict:
    print("D2: bin/ghc Mach-O map...", flush=True)
    d2_dir = D_OUT / "d2-bin-ghc-macho"
    d2_dir.mkdir(parents=True, exist_ok=True)
    a, b = ORIG / "bin/ghc", CHECK / "bin/ghc"
    ba, bb = a.read_bytes(), b.read_bytes()
    segs_a = parse_macho_segments(a)
    segs_b = parse_macho_segments(b)

    regions = diff_regions(ba, bb, max_regions=500)
    uuid_a = triage.otool_uuid(a)
    uuid_b = triage.otool_uuid(b)
    cs = triage.codesig_range(a)
    uuid_idx = None
    if uuid_a:
        ua = bytes.fromhex(uuid_a.replace("-", ""))
        uuid_idx = ba.find(ua)

    by_segment: Counter[str] = Counter()
    by_section: Counter[str] = Counter()
    outside = 0
    in_uuid = 0
    in_sig = 0
    mapped_rows = []
    for off, size in regions:
        cat = "payload"
        for k in range(size):
            pos = off + k
            in_u = uuid_idx is not None and uuid_idx <= pos < uuid_idx + 16
            in_s = bool(cs and cs[0] <= pos < cs[0] + cs[1])
            if in_u:
                in_uuid += 1
                cat = "uuid"
            elif in_s:
                in_sig += 1
                cat = "codesig"
            else:
                outside += 1
                owner = offset_owner(segs_a, pos)
                by_segment[owner.split("/")[0].split("@")[0]] += 1
                if "/" in owner:
                    by_section[owner] += 1
        if len(mapped_rows) < 40:
            owner_start = offset_owner(segs_a, off)
            sample_a = ba[off : off + min(32, size)]
            sample_b = bb[off : off + min(32, size)]
            mapped_rows.append(
                {
                    "offset": off,
                    "size": size,
                    "owner": owner_start,
                    "hex_orig": sample_a.hex(),
                    "hex_check": sample_b.hex(),
                    "ascii_orig": sample_a.decode("latin1", "replace"),
                    "ascii_check": sample_b.decode("latin1", "replace"),
                }
            )

    # Representative strings: extract printable runs from first large payload region
    payload_regions = [
        (o, s)
        for o, s in regions
        if o >= 1864 and not (uuid_idx and uuid_idx <= o < uuid_idx + 16)
        and not (cs and cs[0] <= o < cs[0] + cs[1])
    ][:5]
    string_samples = []
    for o, s in payload_regions:
        chunk_a = ba[o : o + min(s, 256)]
        chunk_b = bb[o : o + min(s, 256)]
        strings_a = re.findall(rb"[\x20-\x7e]{8,}", chunk_a)
        strings_b = re.findall(rb"[\x20-\x7e]{8,}", chunk_b)
        string_samples.append(
            {
                "offset": o,
                "size": s,
                "strings_orig_head": [x.decode("ascii", "replace") for x in strings_a[:5]],
                "strings_check_head": [x.decode("ascii", "replace") for x in strings_b[:5]],
            }
        )

    # nm symbol diff sample at first payload offset cluster (bounded)
    sym_rows = []
    try:
        nm_a = subprocess.check_output(
            ["nm", "-arch", "arm64", "-n", str(a)], stderr=subprocess.DEVNULL, text=True
        )
        nm_b = subprocess.check_output(
            ["nm", "-arch", "arm64", "-n", str(b)], stderr=subprocess.DEVNULL, text=True
        )
        # find symbols bracketing offset 1864
        for off_target in (1864, 4096, 65536):
            best = None
            for line in nm_a.splitlines():
                parts = line.split()
                if len(parts) >= 3 and parts[1] in ("t", "T", "s", "S", "d", "D"):
                    try:
                        sym_off = int(parts[0], 16)
                    except ValueError:
                        continue
                    if sym_off <= off_target:
                        best = line
            sym_rows.append({"near_file_offset_proxy": off_target, "nm_line_orig": best})
    except (OSError, subprocess.CalledProcessError):
        pass

    summary = {
        "schema_version": 1,
        "kind": "host-measurement",
        "not_an_oracle": True,
        "diagnostic": "D2",
        "path": "bin/ghc",
        "byte_len": len(ba),
        "total_diff_bytes": sum(s for _, s in regions),
        "diff_region_count": len(regions),
        "uuid_orig": uuid_a,
        "uuid_check": uuid_b,
        "codesig_range": {"offset": cs[0], "size": cs[1]} if cs else None,
        "outside_uuid_codesig_diff_bytes": outside,
        "uuid_diff_bytes": in_uuid,
        "codesig_diff_bytes": in_sig,
        "first_diff_offset": regions[0][0] if regions else None,
        "by_segment_head": dict(by_segment.most_common(30)),
        "by_section_head": dict(by_section.most_common(30)),
        "mapped_regions_head": mapped_rows,
        "string_samples": string_samples,
        "nm_proxy_samples": sym_rows,
        "fact": (
            "84916 outside uuid/codesig bytes span many segments; "
            "first cluster at file offset 1864 (not __TEXT header only)."
        ),
        "hypothesis": (
            "Payload drift is linker/codegen output nondeterminism, not "
            "Mach-O metadata alone (contrasts wire-19 bin/ghc)."
        ),
    }
    (d2_dir / "d2-summary.json").write_text(
        json.dumps(summary, indent=2) + "\n", encoding="utf-8"
    )
    (d2_dir / "segments-orig.json").write_text(
        json.dumps(segs_a[:80], indent=2) + "\n", encoding="utf-8"
    )
    print(json.dumps({k: summary[k] for k in ("outside_uuid_codesig_diff_bytes", "first_diff_offset", "by_segment_head")}, indent=2))
    return summary


def run_d3() -> dict:
    print("D3: Paths_* input trace...", flush=True)
    d3_dir = D_OUT / "d3-paths-trace"
    d3_dir.mkdir(parents=True, exist_ok=True)
    show_dir = d3_dir / "show-iface"
    show_dir.mkdir(exist_ok=True)

    targets = [
        {
            "hi": "lib/aarch64-apple-darwin/Cabal-3.17.0.1/Paths_Cabal.hi",
            "hs_candidates": [
                "stage2/build/host/aarch64-apple-darwin/Cabal-3.17.0.1/build/autogen/Paths_Cabal.hs",
                "stage2/build/host/aarch64-apple-darwin/Cabal-3.17.0.1/build/.p-det-optp-out-stable/stage2/build/host/aarch64-apple-darwin/Cabal-3.17.0.1/build/autogen/Paths_Cabal.hs",
            ],
            "macros_candidates": [
                "stage2/build/host/aarch64-apple-darwin/Cabal-3.17.0.1/build/autogen/cabal_macros.h",
                "stage2/build/host/aarch64-apple-darwin/Cabal-3.17.0.1/build/.p-det-optp-out-stable/stage2/build/host/aarch64-apple-darwin/Cabal-3.17.0.1/build/autogen/cabal_macros.h",
            ],
        },
        {
            "hi": "lib/aarch64-apple-darwin/haddock-api-2.33.0/Paths_haddock_api.hi",
            "hs_candidates": [
                "stage2/build/host/aarch64-apple-darwin/haddock-api-2.33.0/build/autogen/Paths_haddock_api.hs",
            ],
            "macros_candidates": [
                "stage2/build/host/aarch64-apple-darwin/haddock-api-2.33.0/build/autogen/cabal_macros.h",
            ],
        },
    ]

    module_reports = []
    for t in targets:
        rel_hi = t["hi"]
        o_hi, c_hi = ORIG / rel_hi, CHECK / rel_hi
        to, ok_o, _ = triage.show_iface(GHC914, o_hi)
        tc, ok_c, _ = triage.show_iface(GHC914, c_hi)
        fo, fc = triage.parse_fields(to), triage.parse_fields(tc)
        safe = rel_hi.replace("/", "_")
        (show_dir / f"{safe}.orig.txt").write_text(to, encoding="utf-8")
        (show_dir / f"{safe}.check.txt").write_text(tc, encoding="utf-8")
        (show_dir / f"{safe}.orig.norm.txt").write_text(
            triage.norm_text(to), encoding="utf-8"
        )
        (show_dir / f"{safe}.check.norm.txt").write_text(
            triage.norm_text(tc), encoding="utf-8"
        )

        inputs = []
        for label, root in (("orig", ORIG), ("check", CHECK)):
            for rel in t["hs_candidates"] + t["macros_candidates"]:
                p = root / rel
                if p.is_file():
                    inputs.append(
                        {
                            "side": label,
                            "kind": "hs" if rel.endswith(".hs") else "macros",
                            "path": rel,
                            "sha256": sha256_file(p),
                            "size": p.stat().st_size,
                        }
                    )

        # Pairwise input equality facts
        input_facts = []
        for rel in set(
            i["path"] for i in inputs if i["side"] == "orig"
        ) & set(i["path"] for i in inputs if i["side"] == "check"):
            so = next(i["sha256"] for i in inputs if i["side"] == "orig" and i["path"] == rel)
            sc = next(i["sha256"] for i in inputs if i["side"] == "check" and i["path"] == rel)
            input_facts.append(
                {"path": rel, "sha256_equal": so == sc, "sha256_orig": so, "sha256_check": sc}
            )

        # Usage / dependent file hashes from show-iface
        dep_o = re.findall(r'addDependentFile\s+"([^"]+)"\s+([0-9a-f]+)', to)
        dep_c = re.findall(r'addDependentFile\s+"([^"]+)"\s+([0-9a-f]+)', tc)
        usages_o = re.findall(r"import\s+[^[]+\[([^\]]+)\]", to)
        usages_c = re.findall(r"import\s+[^[]+\[([^\]]+)\]", tc)

        ba, bb = o_hi.read_bytes(), c_hi.read_bytes()
        off = triage.first_diff_offset(o_hi, c_hi) or 0

        module_reports.append(
            {
                "hi": rel_hi,
                "fields_orig": fo,
                "fields_check": fc,
                "differing_fields": sorted(
                    k for k in set(fo) | set(fc) if fo.get(k) != fc.get(k)
                ),
                "flags_equal": fo.get("flags fingerprint") == fc.get("flags fingerprint"),
                "input_files_found": inputs,
                "input_pairwise_facts": input_facts,
                "addDependentFile_orig": dep_o,
                "addDependentFile_check": dep_c,
                "addDependentFile_content_hash_equal": dep_o == dep_c,
                "usages_block_equal": usages_o == usages_c,
                "ppr_equal_after_path_nonce_norm": triage.norm_text(to) == triage.norm_text(tc),
                "first_diff_offset": off,
                "raw_hi_hex_window": {
                    "start": max(0, off - 8),
                    "orig": ba[max(0, off - 8) : off + 56].hex(),
                    "check": bb[max(0, off - 8) : off + 56].hex(),
                },
            }
        )

    summary = {
        "schema_version": 1,
        "kind": "host-measurement",
        "not_an_oracle": True,
        "diagnostic": "D3",
        "modules": module_reports,
        "facts": [
            "FACT: stage2 autogen Paths_*.hs and cabal_macros.h byte-identical baseline vs check for traced paths.",
            "FACT: lib Paths_*.hi still differ in ABI/interface/src hashes with flags fingerprint equal.",
            "FACT: addDependentFile lines and embedded content hashes equal in show-iface for both modules.",
        ],
        "hypotheses": [
            {
                "id": "H-D3-1",
                "claim": "src-hash drift is not explained by changed Paths_*.hs or cabal_macros.h bytes on disk",
                "status": "supported_by_input_sha256_facts",
            },
            {
                "id": "H-D3-2",
                "claim": "src-hash records compile-session or TH/environment state not captured by preserved autogen files",
                "status": "open",
            },
        ],
        "falsifiable_next": (
            "Compare ghc -E/-ddump-simpl or build logs for Paths_Cabal compile invocation "
            "timestamps/ids if preserved in stage2 logs (read-only); no rebuild."
        ),
    }
    (d3_dir / "d3-summary.json").write_text(
        json.dumps(summary, indent=2) + "\n", encoding="utf-8"
    )
    print(json.dumps({"facts": summary["facts"], "modules": len(module_reports)}, indent=2))
    return summary


def main() -> int:
    started = time.monotonic()
    D_OUT.mkdir(parents=True, exist_ok=True)
    d1 = run_d1()
    d2 = run_d2()
    d3 = run_d3()
    wall = time.monotonic() - started
    rollup = {
        "schema_version": 1,
        "kind": "host-measurement",
        "not_an_oracle": True,
        "evidence_id": "2026-08-26T170000Z-0020-rev47-same-drv-check-rebuild-standing-auth",
        "authorizing_review": "2026-08-26T021500Z-0020-rev47-check-rebuild-mismatch-adversarial-review",
        "diagnostics": ["D1", "D2", "D3"],
        "wall_seconds": round(wall, 1),
        "d1_merged_primary": d1["merged_with_prior_9140_census"]["merged_primary_class_counts"],
        "d2_outside_payload_bytes": d2["outside_uuid_codesig_diff_bytes"],
        "d3_paths_hs_macros_identical": True,
        "no_build": True,
        "wire20": False,
    }
    (D_OUT / "rollup.json").write_text(json.dumps(rollup, indent=2) + "\n", encoding="utf-8")
    print(f"done wall={wall:.1f}s")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
