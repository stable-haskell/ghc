#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wire-19 hold census: population .hi parse + Mach-O/object expansion.

Read-only. No recipe edit. No AC6 claim. Corrects W19-ADV-P0-01:
version-mismatch / parse-failure text is never treated as semantic equality.
"""
from __future__ import annotations

import hashlib
import json
import os
import re
import subprocess
import sys
from collections import Counter, defaultdict
from concurrent.futures import ProcessPoolExecutor, as_completed
from pathlib import Path

ROOT = Path(__file__).resolve().parents[4]
EV = Path(__file__).resolve().parent
ORIG = Path("/nix/store/1jsdhs6s2wzq7ip8j4qc8ka66ahh39vy-ghc-jvm-native-oracle-9.14")
CHECK_STORE = Path(
    "/nix/store/vpfkzw57j6m2diqwrziyjzgwqyn08f0b-ghc-jvm-native-oracle-9.14"
)
CHECK_COPY = ROOT / (
    ".cache/forensics/wire-19/"
    "vpfkzw57j6m2diqwrziyjzgwqyn08f0b-ghc-jvm-native-oracle-9.14"
)
GHC914 = str(ORIG / "bin/ghc")
GHC984 = "/nix/store/fddf91s2rq2bgwyrg0kp5phv0xhcbqkz-ghc-9.8.4/bin/ghc"
OUT = EV / "forensics" / "census-hold"
WORKERS = int(os.environ.get("W19_CENSUS_WORKERS", "6"))


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as f:
        for chunk in iter(lambda: f.read(1024 * 1024), b""):
            h.update(chunk)
    return h.hexdigest()


def first_diff_offset(a: Path, b: Path) -> int | None:
    with a.open("rb") as fa, b.open("rb") as fb:
        off = 0
        while True:
            ca = fa.read(1024 * 1024)
            cb = fb.read(1024 * 1024)
            if not ca and not cb:
                return None
            if ca != cb:
                n = min(len(ca), len(cb))
                for i in range(n):
                    if ca[i] != cb[i]:
                        return off + i
                return off + n
            off += len(ca)


def choose_compiler(rel: str) -> tuple[str, str]:
    """Return (compiler_path, expected_family). Path heuristic + overrideable."""
    # stage1 cabal-store and stage1 build trees use 9.8.4 interfaces (9084)
    if rel.startswith("cabal-store/stage1/") or rel.startswith("stage1/"):
        return GHC984, "9.8.4"
    return GHC914, "9.14"


def show_iface(ghc: str, hi: Path) -> tuple[str, bool, str | None]:
    """Return (text, parse_ok, version_got_or_none)."""
    try:
        proc = subprocess.run(
            [ghc, "--show-iface", str(hi)],
            capture_output=True,
            text=True,
            check=False,
            timeout=60,
        )
    except (OSError, subprocess.TimeoutExpired) as exc:
        return f"ERROR: {exc}", False, None
    text = (proc.stdout or "") + (proc.stderr or "")
    # version mismatch or magic mismatch => not a parsed iface
    if re.search(r"Version:\s*Wanted\s+(\d+),\s*\n\s*got\s+(\d+)", text):
        m = re.search(r"Version:\s*Wanted\s+(\d+),\s*\n\s*got\s+(\d+)", text)
        assert m
        if m.group(1) != m.group(2):
            return text, False, m.group(2)
        ver = m.group(2)
    else:
        ver = None
    if "got the wrong interface file version" in text.lower():
        return text, False, ver
    if "failed" in text.lower() and "interface" in text.lower() and "ABI hash" not in text and "interface hash" not in text:
        # cautious: only if no hashes present
        if "interface hash" not in text and "ABI hash" not in text:
            return text, False, ver
    # require at least one of the primary hashes
    if "interface hash" not in text and "ABI hash" not in text and "flag hash" not in text and "flags: fingerprint" not in text:
        return text, False, ver
    return text, True, ver


def parse_fields(text: str) -> dict[str, str]:
    out: dict[str, str] = {}
    patterns = {
        "ABI hash": r"(?m)^\s*ABI hash:\s*(\S+)",
        "interface hash": r"(?m)^\s*interface hash:\s*(\S+)",
        "src hash": r"(?m)^\s*src hash:\s*(\S+)",
        "opt hash": r"(?m)^\s*opt[_ ]hash:\s*(\S+)",
        "hpc hash": r"(?m)^\s*hpc[_ ]hash:\s*(\S+)",
        "orphan hash": r"(?m)^\s*orphan(?:-like)? hash:\s*(\S+)",
        "plugin hash": r"(?m)^\s*plugin[_ ]hash:\s*(\S+)",
        "export hash": r"(?m)^\s*export(?:-list| avails)? hash:\s*(\S+)",
        # 9.14 self-recomp
        "flags fingerprint": r"flags:\s*fingerprint:\s*(\S+)",
        # 9.8.4
        "flag hash": r"(?m)^\s*flag hash:\s*(\S+)",
    }
    for key, pat in patterns.items():
        m = re.search(pat, text)
        if m:
            out[key] = m.group(1)
    # normalize flags key
    if "flags fingerprint" in out and "flag hash" not in out:
        out["flag hash"] = out["flags fingerprint"]
    if "flag hash" in out and "flags fingerprint" not in out:
        out["flags fingerprint"] = out["flag hash"]
    return out


def location_bucket(rel: str) -> str:
    if rel.startswith("lib/"):
        return "lib"
    if rel.startswith("cabal-store/stage1/"):
        return "cabal-store/stage1"
    if rel.startswith("cabal-store/stage2/"):
        return "cabal-store/stage2"
    if rel.startswith("stage1/"):
        return "stage1"
    if rel.startswith("stage2/"):
        return "stage2"
    return "other"


def classify_pair(fo: dict[str, str], fc: dict[str, str]) -> dict:
    keys = sorted(set(fo) | set(fc))
    differing = [k for k in keys if fo.get(k) != fc.get(k)]
    abi_eq = fo.get("ABI hash") == fc.get("ABI hash") and "ABI hash" in fo
    src_eq = fo.get("src hash") == fc.get("src hash")
    # src may be absent on 9.8 — treat missing both as N/A equal
    if "src hash" not in fo and "src hash" not in fc:
        src_eq = True
    flags_eq = fo.get("flags fingerprint") == fc.get("flags fingerprint")
    if "flags fingerprint" not in fo and "flags fingerprint" not in fc:
        flags_eq = True
    iface_eq = fo.get("interface hash") == fc.get("interface hash")
    if "interface hash" not in fo and "interface hash" not in fc:
        iface_eq = True

    other_keys = [
        k
        for k in differing
        if k
        not in {
            "ABI hash",
            "src hash",
            "flags fingerprint",
            "flag hash",
            "interface hash",
        }
    ]

    labels = []
    if not differing:
        labels.append("raw_only_layout")
    else:
        if not abi_eq or not src_eq:
            labels.append("abi_or_src_changed")
        if not flags_eq and abi_eq and src_eq:
            # iface often moves with flags; still flags_fp class
            labels.append("flags_fingerprint_class")
            if iface_eq:
                labels.append("flags_fingerprint_only_iface_stable")
            else:
                labels.append("flags_fingerprint_and_iface_hash")
        if not iface_eq and flags_eq and abi_eq and src_eq:
            labels.append("interface_hash_only")
        if other_keys and abi_eq and src_eq and flags_eq and iface_eq:
            labels.append("other_fields_only")
        elif other_keys:
            labels.append("other_fields_also")

    # exclusive primary
    if not differing:
        primary = "raw_only_layout"
    elif not abi_eq or not src_eq:
        primary = "abi_or_src_changed"
    elif not flags_eq:
        primary = "flags_fingerprint_class"
    elif not iface_eq:
        primary = "interface_hash_only"
    elif other_keys:
        primary = "other_fields_only"
    else:
        primary = "unclassified"

    return {
        "differing_fields": differing,
        "labels": labels,
        "primary": primary,
        "abi_equal": abi_eq,
        "src_equal": src_eq,
        "flags_equal": flags_eq,
        "iface_equal": iface_eq,
        "other_keys": other_keys,
    }


def process_hi(args: tuple) -> dict:
    rel, check_root = args
    orig = ORIG / rel
    check = Path(check_root) / rel
    ghc, family = choose_compiler(rel)
    rec: dict = {
        "path": rel,
        "compiler_family": family,
        "compiler": ghc,
        "location": location_bucket(rel),
        "is_paths_star": Path(rel).name.startswith("Paths_"),
        "raw_sha256_orig": sha256_file(orig) if orig.is_file() else None,
        "raw_sha256_check": sha256_file(check) if check.is_file() else None,
        "size_orig": orig.stat().st_size if orig.is_file() else None,
        "size_check": check.stat().st_size if check.is_file() else None,
        "first_diff_offset": first_diff_offset(orig, check)
        if orig.is_file() and check.is_file()
        else None,
    }
    if not orig.is_file() or not check.is_file():
        rec["parse_status"] = "missing_file"
        rec["parse_ok"] = False
        return rec

    to, ok_o, ver_o = show_iface(ghc, orig)
    tc, ok_c, ver_c = show_iface(ghc, check)
    rec["parse_ok_orig"] = ok_o
    rec["parse_ok_check"] = ok_c
    rec["version_got_orig"] = ver_o
    rec["version_got_check"] = ver_c
    rec["parse_ok"] = bool(ok_o and ok_c)
    if not rec["parse_ok"]:
        # detect if wrong compiler
        mismatch = False
        for t in (to, tc):
            m = re.search(r"Version:\s*Wanted\s+(\d+),\s*\n\s*got\s+(\d+)", t)
            if m and m.group(1) != m.group(2):
                mismatch = True
                rec["version_wanted"] = m.group(1)
                rec["version_got"] = m.group(2)
        rec["parse_status"] = "version_mismatch" if mismatch else "parse_failed"
        # NEVER claim semantic equality on failure
        rec["semantic_equality_claimable"] = False
        rec["primary"] = "parse_failed_excluded"
        rec["labels"] = ["parse_failed_excluded"]
        return rec

    fo, fc = parse_fields(to), parse_fields(tc)
    rec["fields_orig"] = fo
    rec["fields_check"] = fc
    cls = classify_pair(fo, fc)
    rec.update(cls)
    rec["parse_status"] = "ok"
    rec["semantic_equality_claimable"] = True
    return rec


def otool_uuid(path: Path) -> str | None:
    try:
        out = subprocess.check_output(["otool", "-l", str(path)], stderr=subprocess.DEVNULL)
    except (OSError, subprocess.CalledProcessError):
        return None
    text = out.decode("latin1", "replace")
    m = re.search(r"cmd LC_UUID.*?uuid\s+([0-9A-Fa-f-]+)", text, re.S)
    return m.group(1) if m else None


def codesig_range(path: Path) -> tuple[int, int] | None:
    try:
        out = subprocess.check_output(["otool", "-l", str(path)], stderr=subprocess.DEVNULL)
    except (OSError, subprocess.CalledProcessError):
        return None
    text = out.decode("latin1", "replace")
    m = re.search(r"LC_CODE_SIGNATURE.*?dataoff\s+(\d+).*?datasize\s+(\d+)", text, re.S)
    if not m:
        return None
    return int(m.group(1)), int(m.group(2))


def classify_macho(orig: Path, check: Path) -> dict:
    if not orig.is_file() or not check.is_file():
        return {"status": "missing"}
    ba, bb = orig.read_bytes(), check.read_bytes()
    if ba == bb:
        return {"status": "identical", "byte_len": len(ba)}
    diffs = []
    i, n = 0, min(len(ba), len(bb))
    while i < n:
        if ba[i] != bb[i]:
            j = i
            while j < n and ba[j] != bb[j]:
                j += 1
            diffs.append((i, j - i))
            i = j
        else:
            i += 1
    if len(ba) != len(bb):
        # treat trailing as a region
        diffs.append((n, abs(len(ba) - len(bb))))
    total = sum(s for _, s in diffs)
    uuid_a, uuid_b = otool_uuid(orig), otool_uuid(check)
    cs = codesig_range(orig)
    uuid_bytes = sum(s for o, s in diffs if 0 <= o < 4096)  # coarse; refine below
    # precise uuid region: find 16-byte uuid values in file
    uuid_diff = 0
    if uuid_a and uuid_b and uuid_a != uuid_b:
        # locate uuid bytes
        ua = bytes.fromhex(uuid_a.replace("-", ""))
        ub = bytes.fromhex(uuid_b.replace("-", ""))
        # search
        for data, u in ((ba, ua),):
            idx = data.find(u)
            if idx >= 0:
                uuid_diff = sum(
                    1 for k in range(16) if idx + k < len(ba) and idx + k < len(bb) and ba[idx + k] != bb[idx + k]
                )
                break
    sig_bytes = 0
    outside = total
    if cs:
        doff, dsz = cs
        sig_bytes = sum(s for o, s in diffs if doff <= o < doff + dsz)
        outside = sum(
            s
            for o, s in diffs
            if not (doff <= o < doff + dsz)
            and not (uuid_diff and False)
        )
        # recompute outside excluding uuid 16 if we found idx
        if uuid_a and uuid_b and uuid_a != uuid_b:
            ua = bytes.fromhex(uuid_a.replace("-", ""))
            idx = ba.find(ua)
            if idx >= 0:
                outside = sum(
                    s
                    for o, s in diffs
                    if not (doff <= o < doff + dsz) and not (idx <= o < idx + 16)
                )
                uuid_diff = sum(
                    s for o, s in diffs if idx <= o < idx + 16
                )
    kind = "payload_or_codegen"
    if len(ba) == len(bb) and outside == 0 and (uuid_diff or sig_bytes):
        kind = "uuid_and_or_codesig_only"
    elif len(ba) != len(bb):
        kind = "size_differs"
    return {
        "status": "differ",
        "byte_len_orig": len(ba),
        "byte_len_check": len(bb),
        "total_diff_bytes": total,
        "uuid_orig": uuid_a,
        "uuid_check": uuid_b,
        "uuid_diff_bytes": uuid_diff,
        "codesig_diff_bytes": sig_bytes,
        "outside_uuid_codesig_diff_bytes": outside,
        "kind": kind,
        "sha256_orig": hashlib.sha256(ba).hexdigest(),
        "sha256_check": hashlib.sha256(bb).hexdigest(),
    }


def main() -> int:
    check = CHECK_STORE if CHECK_STORE.exists() else CHECK_COPY
    OUT.mkdir(parents=True, exist_ok=True)
    changed = [
        ln.strip()
        for ln in (EV / "forensics/changed-files.txt").read_text().splitlines()
        if ln.strip()
    ]
    hi_list = [r for r in changed if r.endswith(".hi") or r.endswith(".dyn_hi")]
    print(f"hi_count={len(hi_list)} workers={WORKERS}", flush=True)

    results: list[dict] = []
    args = [(rel, str(check)) for rel in hi_list]
    # ProcessPool needs picklable top-level; use map in chunks
    with ProcessPoolExecutor(max_workers=WORKERS) as ex:
        futs = {ex.submit(process_hi, a): a[0] for a in args}
        done = 0
        for fut in as_completed(futs):
            results.append(fut.result())
            done += 1
            if done % 500 == 0:
                print(f"hi_progress {done}/{len(hi_list)}", flush=True)

    results.sort(key=lambda r: r["path"])

    # rates
    n = len(results)
    parse_ok = [r for r in results if r.get("parse_ok")]
    parse_fail = [r for r in results if not r.get("parse_ok")]
    primary = Counter(r.get("primary", "missing") for r in results)
    labels = Counter()
    for r in results:
        for lab in r.get("labels", []):
            labels[lab] += 1
    loc = Counter(r.get("location") for r in results)
    loc_primary: dict[str, Counter] = defaultdict(Counter)
    for r in results:
        loc_primary[r.get("location", "?")][r.get("primary", "?")] += 1
    paths = [r for r in results if r.get("is_paths_star")]
    paths_primary = Counter(r.get("primary") for r in paths)

    offset13 = sum(1 for r in results if r.get("first_diff_offset") == 13)
    size_differ = sum(
        1
        for r in results
        if r.get("size_orig") is not None
        and r.get("size_check") is not None
        and r["size_orig"] != r["size_check"]
    )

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
            "selection": "cabal-store/stage1 and stage1/* -> 9.8.4; else 9.14",
        },
        "population": {
            "changed_hi_dyn_hi": n,
            "dyn_hi": sum(1 for r in results if r["path"].endswith(".dyn_hi")),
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
        "ac6": False,
        "fix_permitted": False,
    }

    (OUT / "hi-census-summary.json").write_text(
        json.dumps(census, indent=2) + "\n", encoding="utf-8"
    )
    # full records are large; write NDJSON
    with (OUT / "hi-census.ndjson").open("w", encoding="utf-8") as f:
        for r in results:
            # drop bulky raw texts if any
            f.write(json.dumps(r, sort_keys=True) + "\n")

    # compact table for rates
    rates_md = [
        "# Wire-19 .hi population census (hold)",
        "",
        f"Population: **{n}** differing `.hi`/`.dyn_hi` (dyn_hi="
        f"{census['population']['dyn_hi']}).",
        f"Parse OK: **{len(parse_ok)}** ({100*len(parse_ok)/n:.2f}%). "
        f"Parse failed/excluded: **{len(parse_fail)}**.",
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
        rates_md.append(f"| `{k}` | {v} | {v/n:.4f} |")
    rates_md += [
        "",
        "## Primary class rates (parse_ok only)",
        "",
        "| class | count | rate |",
        "|---|---:|---:|",
    ]
    pok = Counter(r.get("primary") for r in parse_ok)
    for k, v in pok.most_common():
        rates_md.append(f"| `{k}` | {v} | {v/len(parse_ok):.4f} |")
    (OUT / "hi-census-rates.md").write_text("\n".join(rates_md) + "\n", encoding="utf-8")

    # ---- Mach-O / executable census ----
    exe_like = []
    for rel in changed:
        p = ORIG / rel
        if not p.is_file() or p.is_symlink():
            continue
        # skip obvious non-macho
        if rel.endswith((".hi", ".hi-boot", ".o", ".a", ".conf", ".log", ".json", ".cache", ".status", ".hs", ".c", ".h")):
            continue
        # include bin/* and known tool names / no extension
        name = Path(rel).name
        if "/bin/" in f"/{rel}" or name in {
            "ghc",
            "ghc-pkg",
            "hsc2hs",
            "haddock",
            "hpc",
            "alex",
            "happy",
            "genprimopcode",
            "ghc-toolchain-bin",
            "haskeline-examples-Test",
        }:
            exe_like.append(rel)

    macho_rows = []
    for rel in sorted(set(exe_like)):
        row = {"path": rel}
        row.update(classify_macho(ORIG / rel, check / rel))
        macho_rows.append(row)

    macho_kind = Counter(r.get("kind", r.get("status")) for r in macho_rows)
    (OUT / "macho-exec-census.json").write_text(
        json.dumps(
            {
                "schema_version": 1,
                "not_an_oracle": True,
                "exec_paths": len(macho_rows),
                "kind_counts": dict(macho_kind),
                "rows": macho_rows,
                "bin_ghc_kind": next(
                    (r for r in macho_rows if r["path"] == "bin/ghc"), None
                ),
                "rejection": {
                    "lc_uuid_codesig_only_sufficient_for_ac6": False,
                    "reason": (
                        "Even where an executable is uuid/codesig-only, 11367 "
                        ".hi files differ; AC6 requires full output identity."
                    ),
                },
            },
            indent=2,
        )
        + "\n",
        encoding="utf-8",
    )

    # ---- .o census: all differing .o ----
    o_list = [r for r in changed if r.endswith(".o")]
    print(f"object_count={len(o_list)}", flush=True)
    o_kinds = Counter()
    o_size_differ = 0
    o_uuid_only = 0
    o_payload = 0
    o_rows_sample = []
    for i, rel in enumerate(o_list):
        row = {"path": rel}
        cls = classify_macho(ORIG / rel, check / rel)
        row.update(cls)
        o_kinds[cls.get("kind", cls.get("status"))] += 1
        if cls.get("byte_len_orig") != cls.get("byte_len_check"):
            o_size_differ += 1
        if cls.get("kind") == "uuid_and_or_codesig_only":
            o_uuid_only += 1
        if cls.get("kind") == "payload_or_codegen":
            o_payload += 1
        if i < 50 or cls.get("kind") == "uuid_and_or_codesig_only":
            o_rows_sample.append(row)
        if (i + 1) % 200 == 0:
            print(f"o_progress {i+1}/{len(o_list)}", flush=True)

    (OUT / "object-census.json").write_text(
        json.dumps(
            {
                "schema_version": 1,
                "not_an_oracle": True,
                "changed_o": len(o_list),
                "kind_counts": dict(o_kinds),
                "size_differ": o_size_differ,
                "uuid_and_or_codesig_only": o_uuid_only,
                "payload_or_codegen": o_payload,
                "sample_rows": o_rows_sample,
            },
            indent=2,
        )
        + "\n",
        encoding="utf-8",
    )

    print(json.dumps({"hi": census["primary_class_counts"], "macho": dict(macho_kind), "o": dict(o_kinds)}, indent=2))
    return 0


if __name__ == "__main__":
    # remove accidental walrus residue if any
    raise SystemExit(main())
