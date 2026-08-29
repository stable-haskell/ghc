#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Rev49 / 033000Z deep read-only mismatch triage (3h1j8bps vs yw2v17c) (wire-19-shaped census).

Classifies all changed .hi/.hi-boot; Mach-O UUID/codesig vs payload; setup-config
contamination. No recipe edit. No build. No AC6/Wire20 claim.
"""
from __future__ import annotations

import hashlib
import json
import os
import re
import subprocess
import sys
import time
from collections import Counter, defaultdict
from concurrent.futures import ProcessPoolExecutor, as_completed
from pathlib import Path

ROOT = Path(__file__).resolve().parents[4]
EV = Path(__file__).resolve().parent
ORIG = Path("/nix/store/3h1j8bps6mh9gj1ba3ah2a5jpbim2g78-ghc-jvm-native-oracle-9.14")
CHECK_STORE = Path(
    "/nix/store/yw2v17c59hxrfkzi2gfl3yg1572j7l7d-ghc-jvm-native-oracle-9.14"
)
CHECK_COPY = ROOT / (
    ".cache/forensics/rev49-033000Z/"
    "yw2v17c59hxrfkzi2gfl3yg1572j7l7d-ghc-jvm-native-oracle-9.14"
)
GHC914 = str(ORIG / "bin/ghc")
GHC984 = "/nix/store/fddf91s2rq2bgwyrg0kp5phv0xhcbqkz-ghc-9.8.4/bin/ghc"
OUT = EV / "deep-triage"
WORKERS = int(os.environ.get("REV47_TRIAGE_WORKERS", "6"))

STORE_RE = re.compile(r"/nix/store/[0-9a-z]{32}-ghc-jvm-native-oracle-9\.14")
NONCE_RE = re.compile(r"/nix/var/nix/builds/nix-\d+-\d+")
STORE_RE_B = re.compile(rb"/nix/store/[0-9a-z]{32}-ghc-jvm-native-oracle-9\.14")
NONCE_RE_B = re.compile(rb"/nix/var/nix/builds/nix-\d+-\d+")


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


def norm_text(t: str) -> str:
    t = STORE_RE.sub("/nix/store/<OUT>-ghc-jvm-native-oracle-9.14", t)
    t = NONCE_RE.sub("/nix/var/nix/builds/<NONCE>", t)
    return t


def norm_bytes(b: bytes) -> bytes:
    b = STORE_RE_B.sub(b"/nix/store/<OUT>-ghc-jvm-native-oracle-9.14", b)
    b = NONCE_RE_B.sub(b"/nix/var/nix/builds/<NONCE>", b)
    return b


def choose_compiler(rel: str) -> tuple[str, str]:
    if rel.startswith("cabal-store/stage1/") or rel.startswith("stage1/"):
        return GHC984, "9.8.4"
    return GHC914, "9.14"


def show_iface(ghc: str, hi: Path) -> tuple[str, bool, str | None]:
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
    ver = None
    m = re.search(r"Version:\s*Wanted\s+(\d+),\s*\n\s*got\s+(\d+)", text)
    if m:
        ver = m.group(2)
        if m.group(1) != m.group(2):
            return text, False, ver
    if "got the wrong interface file version" in text.lower():
        return text, False, ver
    if (
        "failed" in text.lower()
        and "interface" in text.lower()
        and "ABI hash" not in text
        and "interface hash" not in text
    ):
        if "interface hash" not in text and "ABI hash" not in text:
            return text, False, ver
    if (
        "interface hash" not in text
        and "ABI hash" not in text
        and "flag hash" not in text
        and "flags: fingerprint" not in text
    ):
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
        "flags fingerprint": r"flags:\s*fingerprint:\s*(\S+)",
        "flag hash": r"(?m)^\s*flag hash:\s*(\S+)",
    }
    for key, pat in patterns.items():
        m = re.search(pat, text)
        if m:
            out[key] = m.group(1)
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
        "is_hi_boot": rel.endswith(".hi-boot"),
        "raw_sha256_orig": sha256_file(orig) if orig.is_file() else None,
        "raw_sha256_check": sha256_file(check) if check.is_file() else None,
        "size_orig": orig.stat().st_size if orig.is_file() else None,
        "size_check": check.stat().st_size if check.is_file() else None,
        "first_diff_offset": first_diff_offset(orig, check)
        if orig.is_file() and check.is_file()
        else None,
    }
    if orig.is_file() and check.is_file():
        ba, bb = orig.read_bytes(), check.read_bytes()
        rec["raw_equal"] = ba == bb
        rec["raw_equal_after_store_nonce_norm"] = norm_bytes(ba) == norm_bytes(bb)
        rec["raw_has_store_ref"] = bool(STORE_RE_B.search(ba) or STORE_RE_B.search(bb))
        rec["raw_has_nonce"] = bool(NONCE_RE_B.search(ba) or NONCE_RE_B.search(bb))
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
        mismatch = False
        for t in (to, tc):
            m = re.search(r"Version:\s*Wanted\s+(\d+),\s*\n\s*got\s+(\d+)", t)
            if m and m.group(1) != m.group(2):
                mismatch = True
                rec["version_wanted"] = m.group(1)
                rec["version_got"] = m.group(2)
        rec["parse_status"] = "version_mismatch" if mismatch else "parse_failed"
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
    rec["ppr_equal"] = to == tc
    rec["ppr_equal_after_path_nonce_norm"] = norm_text(to) == norm_text(tc)
    # Usages / dependent-file lines often embed absolute paths
    usages_o = re.findall(r'addDependentFile\s+"([^"]+)"', to)
    usages_c = re.findall(r'addDependentFile\s+"([^"]+)"', tc)
    rec["addDependentFile_orig"] = usages_o
    rec["addDependentFile_check"] = usages_c
    rec["addDependentFile_equal_after_norm"] = [
        norm_text(a) for a in usages_o
    ] == [norm_text(a) for a in usages_c]
    return rec


def otool_uuid(path: Path) -> str | None:
    try:
        out = subprocess.check_output(
            ["otool", "-l", str(path)], stderr=subprocess.DEVNULL
        )
    except (OSError, subprocess.CalledProcessError):
        return None
    text = out.decode("latin1", "replace")
    m = re.search(r"cmd LC_UUID.*?uuid\s+([0-9A-Fa-f-]+)", text, re.S)
    return m.group(1) if m else None


def codesig_range(path: Path) -> tuple[int, int] | None:
    try:
        out = subprocess.check_output(
            ["otool", "-l", str(path)], stderr=subprocess.DEVNULL
        )
    except (OSError, subprocess.CalledProcessError):
        return None
    text = out.decode("latin1", "replace")
    m = re.search(
        r"LC_CODE_SIGNATURE.*?dataoff\s+(\d+).*?datasize\s+(\d+)", text, re.S
    )
    if not m:
        return None
    return int(m.group(1)), int(m.group(2))


def classify_macho(orig: Path, check: Path) -> dict:
    if not orig.is_file() or not check.is_file():
        return {"status": "missing"}
    ba, bb = orig.read_bytes(), check.read_bytes()
    if ba == bb:
        return {"status": "identical", "byte_len": len(ba)}
    diffs: list[tuple[int, int]] = []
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
        diffs.append((n, abs(len(ba) - len(bb))))
    total = sum(s for _, s in diffs)
    uuid_a, uuid_b = otool_uuid(orig), otool_uuid(check)
    cs = codesig_range(orig)
    uuid_diff = 0
    uuid_idx = None
    if uuid_a and uuid_b and uuid_a != uuid_b:
        ua = bytes.fromhex(uuid_a.replace("-", ""))
        idx = ba.find(ua)
        if idx >= 0:
            uuid_idx = idx
            uuid_diff = sum(s for o, s in diffs if idx <= o < idx + 16)
    sig_bytes = 0
    if cs:
        doff, dsz = cs
        sig_bytes = sum(s for o, s in diffs if doff <= o < doff + dsz)
    outside = total
    if cs or uuid_idx is not None:
        outside = 0
        for o, s in diffs:
            for k in range(s):
                pos = o + k
                in_uuid = uuid_idx is not None and uuid_idx <= pos < uuid_idx + 16
                in_sig = bool(cs and cs[0] <= pos < cs[0] + cs[1])
                if not in_uuid and not in_sig:
                    outside += 1
    # Masked payload equality: zero UUID+codesig regions then compare
    ba_m, bb_m = bytearray(ba), bytearray(bb)
    if uuid_idx is not None and len(ba_m) == len(bb_m):
        for k in range(16):
            ba_m[uuid_idx + k] = 0
            bb_m[uuid_idx + k] = 0
    if cs and len(ba_m) == len(bb_m):
        doff, dsz = cs
        end = min(doff + dsz, len(ba_m))
        for k in range(doff, end):
            ba_m[k] = 0
            bb_m[k] = 0
    masked_equal = len(ba) == len(bb) and bytes(ba_m) == bytes(bb_m)
    kind = "payload_or_codegen"
    if masked_equal and (uuid_diff or sig_bytes):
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
        "masked_uuid_codesig_payload_equal": masked_equal,
        "kind": kind,
        "sha256_orig": hashlib.sha256(ba).hexdigest(),
        "sha256_check": hashlib.sha256(bb).hexdigest(),
        "first_diff_offset": next((o for o, _ in diffs), None),
    }


def analyze_text_contaminant(orig: Path, check: Path) -> dict:
    if not orig.is_file() or not check.is_file():
        return {"status": "missing"}
    ta = orig.read_bytes()
    tb = check.read_bytes()
    if ta == tb:
        return {"status": "identical", "size": len(ta)}
    sa = ta.decode("utf-8", "replace")
    sb = tb.decode("utf-8", "replace")
    stores_a = sorted(set(STORE_RE.findall(sa)))
    stores_b = sorted(set(STORE_RE.findall(sb)))
    nonces_a = sorted(set(NONCE_RE.findall(sa)))
    nonces_b = sorted(set(NONCE_RE.findall(sb)))
    # crude timestamp-ish tokens
    ts_re = re.compile(
        r"\b20\d{2}-\d{2}-\d{2}[T ]\d{2}:\d{2}:\d{2}\b|\b\d{10,13}\b"
    )
    return {
        "status": "differ",
        "size_orig": len(ta),
        "size_check": len(tb),
        "equal_after_store_nonce_norm": norm_bytes(ta) == norm_bytes(tb),
        "store_refs_orig": stores_a,
        "store_refs_check": stores_b,
        "nonces_orig": nonces_a,
        "nonces_check": nonces_b,
        "timestamp_like_hits_orig": len(ts_re.findall(sa)),
        "timestamp_like_hits_check": len(ts_re.findall(sb)),
        "first_diff_offset": first_diff_offset(orig, check),
    }


def deep_hi_samples(check: Path, results: list[dict]) -> list[dict]:
    """Representative decoded-field forensics with nonempty fields."""
    samples: list[str] = []
    # Prefer lib Paths_* + one flags_fp + one abi + one raw_only + cabal-store
    for pred in (
        lambda r: r.get("is_paths_star") and r["path"].startswith("lib/"),
        lambda r: r.get("primary") == "flags_fingerprint_class"
        and r["path"].startswith("lib/"),
        lambda r: r.get("primary") == "abi_or_src_changed"
        and r["path"].startswith("lib/"),
        lambda r: r.get("primary") == "raw_only_layout",
        lambda r: r.get("primary") == "flags_fingerprint_class"
        and "cabal-store" in r["path"],
    ):
        for r in results:
            if r.get("parse_ok") and pred(r) and r["path"] not in samples:
                samples.append(r["path"])
                break
    # Always include known exceptions if present
    for p in (
        "lib/aarch64-apple-darwin/Cabal-3.17.0.1/Paths_Cabal.hi",
        "lib/aarch64-apple-darwin/haddock-api-2.33.0/Paths_haddock_api.hi",
        "lib/aarch64-apple-darwin/base-4.22.0.0/Prelude.hi",
        "lib/aarch64-apple-darwin/ghc-prim-0.13.1/Dummy.hi",
    ):
        if any(r["path"] == p for r in results) and p not in samples:
            samples.append(p)

    out = []
    show_dir = OUT / "show-iface-deep"
    show_dir.mkdir(parents=True, exist_ok=True)
    for rel in samples:
        ghc, family = choose_compiler(rel)
        to, ok_o, _ = show_iface(ghc, ORIG / rel)
        tc, ok_c, _ = show_iface(ghc, check / rel)
        fo, fc = parse_fields(to), parse_fields(tc)
        safe = rel.replace("/", "_")
        (show_dir / f"{safe}.orig.txt").write_text(to, encoding="utf-8", errors="replace")
        (show_dir / f"{safe}.check.txt").write_text(
            tc, encoding="utf-8", errors="replace"
        )
        ba = (ORIG / rel).read_bytes()
        bb = (check / rel).read_bytes()
        # hex window around first diff
        off = first_diff_offset(ORIG / rel, check / rel) or 0
        window = 64
        start = max(0, off - 16)
        hex_o = ba[start : start + window].hex()
        hex_c = bb[start : start + window].hex()
        out.append(
            {
                "path": rel,
                "compiler_family": family,
                "parse_ok": ok_o and ok_c,
                "fields_orig": fo,
                "fields_check": fc,
                "differing_fields": sorted(
                    k for k in set(fo) | set(fc) if fo.get(k) != fc.get(k)
                ),
                "classification": classify_pair(fo, fc) if (ok_o and ok_c) else None,
                "ppr_equal_after_path_nonce_norm": norm_text(to) == norm_text(tc),
                "raw_equal_after_store_nonce_norm": norm_bytes(ba) == norm_bytes(bb),
                "first_diff_offset": off,
                "hex_window_start": start,
                "hex_orig": hex_o,
                "hex_check": hex_c,
                "addDependentFile_orig": re.findall(r'addDependentFile\s+"([^"]+)"', to),
                "addDependentFile_check": re.findall(
                    r'addDependentFile\s+"([^"]+)"', tc
                ),
            }
        )
    return out


def main() -> int:
    started = time.monotonic()
    check = CHECK_STORE if CHECK_STORE.exists() else CHECK_COPY
    if not ORIG.exists() or not check.exists():
        print("missing ORIG or CHECK", file=sys.stderr)
        return 2
    OUT.mkdir(parents=True, exist_ok=True)

    changed = [
        ln.strip()
        for ln in (EV / "forensics/changed-files.txt").read_text().splitlines()
        if ln.strip()
    ]
    hi_list = [
        r for r in changed if r.endswith(".hi") or r.endswith(".hi-boot")
    ]
    print(f"hi_count={len(hi_list)} workers={WORKERS} check={check}", flush=True)

    results: list[dict] = []
    args = [(rel, str(check)) for rel in hi_list]
    with ProcessPoolExecutor(max_workers=WORKERS) as ex:
        futs = {ex.submit(process_hi, a): a[0] for a in args}
        done = 0
        for fut in as_completed(futs):
            results.append(fut.result())
            done += 1
            if done % 500 == 0:
                print(f"hi_progress {done}/{len(hi_list)}", flush=True)

    results.sort(key=lambda r: r["path"])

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
    offset_hist = Counter(r.get("first_diff_offset") for r in results)
    ppr_norm_eq = sum(1 for r in parse_ok if r.get("ppr_equal_after_path_nonce_norm"))
    raw_norm_eq = sum(
        1 for r in results if r.get("raw_equal_after_store_nonce_norm")
    )

    # Paths_* exceptions detail
    paths_detail = []
    for r in paths:
        paths_detail.append(
            {
                "path": r["path"],
                "location": r.get("location"),
                "primary": r.get("primary"),
                "abi_equal": r.get("abi_equal"),
                "flags_equal": r.get("flags_equal"),
                "iface_equal": r.get("iface_equal"),
                "src_equal": r.get("src_equal"),
                "differing_fields": r.get("differing_fields"),
                "ppr_equal_after_path_nonce_norm": r.get(
                    "ppr_equal_after_path_nonce_norm"
                ),
                "raw_equal_after_store_nonce_norm": r.get(
                    "raw_equal_after_store_nonce_norm"
                ),
                "first_diff_offset": r.get("first_diff_offset"),
                "fields_orig": r.get("fields_orig"),
                "fields_check": r.get("fields_check"),
                "addDependentFile_orig": r.get("addDependentFile_orig"),
                "addDependentFile_check": r.get("addDependentFile_check"),
            }
        )

    census = {
        "schema_version": 1,
        "kind": "host-measurement",
        "not_an_oracle": True,
        "evidence_id": "2026-08-30T033000Z-0020-rev49-host-cg-same-drv-residual-hi-characterization",
        "wire19_shaped": True,
        "not_wire_20": True,
        "prior_forensics_defect": (
            "run_forensics.py used wire-19 field regexes that miss GHC 9.14 "
            "'flags: fingerprint:' and indented 'ABI hash:' lines → empty "
            "fields_* and false abi/flags/iface equality on empty==empty"
        ),
        "w19_adv_p0_01_correction": (
            "Version-mismatch or parse-failure show-iface text is never "
            "treated as parsed semantic equality."
        ),
        "compilers": {
            "ghc_9_14": GHC914,
            "ghc_9_8_4": GHC984,
            "selection": "cabal-store/stage1 and stage1/* -> 9.8.4; else 9.14",
        },
        "population": {
            "changed_hi_and_hi_boot": n,
            "hi": sum(1 for r in results if r["path"].endswith(".hi")),
            "hi_boot": sum(1 for r in results if r["path"].endswith(".hi-boot")),
            "parse_ok": len(parse_ok),
            "parse_failed_excluded": len(parse_fail),
            "parse_ok_rate": len(parse_ok) / n if n else 0,
            "ppr_equal_after_path_nonce_norm": ppr_norm_eq,
            "ppr_norm_eq_rate_of_parse_ok": ppr_norm_eq / len(parse_ok)
            if parse_ok
            else 0,
            "raw_equal_after_store_nonce_norm": raw_norm_eq,
            "first_diff_offset_histogram_top": dict(offset_hist.most_common(20)),
            "first_diff_offset_13": offset_hist.get(13, 0),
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
        "by_location": dict(loc),
        "primary_by_location": {k: dict(v) for k, v in loc_primary.items()},
        "paths_star": {
            "count": len(paths),
            "primary_counts": dict(paths_primary),
            "detail": paths_detail,
        },
        "ac6": False,
        "fix_permitted": False,
        "wire20_permitted": False,
        "wall_seconds": None,
    }

    (OUT / "hi-census-summary.json").write_text(
        json.dumps(census, indent=2) + "\n", encoding="utf-8"
    )
    with (OUT / "hi-census.ndjson").open("w", encoding="utf-8") as f:
        for r in results:
            f.write(json.dumps(r, sort_keys=True) + "\n")

    print("deep hi samples...", flush=True)
    samples = deep_hi_samples(check, results)
    (OUT / "hi-deep-samples.json").write_text(
        json.dumps(
            {
                "schema_version": 1,
                "kind": "host-measurement",
                "not_an_oracle": True,
                "samples": samples,
            },
            indent=2,
        )
        + "\n",
        encoding="utf-8",
    )

    # ---- Mach-O / executable / object / archive ----
    print("mach-o / objects / archives...", flush=True)
    exe_like = []
    for rel in changed:
        p = ORIG / rel
        if not p.is_file() or p.is_symlink():
            continue
        if rel.endswith(
            (
                ".hi",
                ".hi-boot",
                ".o",
                ".a",
                ".conf",
                ".log",
                ".json",
                ".cache",
                ".status",
                ".hs",
                ".c",
                ".h",
            )
        ):
            continue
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
            "setup",
            "deriveConstants",
            "genapply",
            "unlit",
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
                "kind": "host-measurement",
                "not_an_oracle": True,
                "exec_paths": len(macho_rows),
                "kind_counts": dict(macho_kind),
                "rows": macho_rows,
                "bin_ghc": next(
                    (r for r in macho_rows if r["path"] == "bin/ghc"), None
                ),
            },
            indent=2,
        )
        + "\n",
        encoding="utf-8",
    )

    o_list = [r for r in changed if r.endswith(".o")]
    # Sample stratified: first 200 + all under lib/
    o_sample = []
    seen = set()
    for rel in o_list:
        if rel.startswith("lib/") and rel not in seen:
            o_sample.append(rel)
            seen.add(rel)
    for rel in o_list:
        if len(o_sample) >= 400:
            break
        if rel not in seen:
            o_sample.append(rel)
            seen.add(rel)
    o_kinds: Counter[str] = Counter()
    o_rows = []
    for rel in o_sample:
        cls = classify_macho(ORIG / rel, check / rel)
        o_kinds[cls.get("kind", cls.get("status", "?"))] += 1
        if len(o_rows) < 50:
            o_rows.append({"path": rel, **cls})
    a_list = [r for r in changed if r.endswith(".a")]
    a_kinds: Counter[str] = Counter()
    a_rows = []
    for rel in a_list:
        cls = classify_macho(ORIG / rel, check / rel)
        # archives aren't Mach-O; classify_macho still does byte region analysis
        a_kinds[cls.get("kind", cls.get("status", "?"))] += 1
        a_rows.append({"path": rel, **cls})
    (OUT / "object-archive-census.json").write_text(
        json.dumps(
            {
                "schema_version": 1,
                "kind": "host-measurement",
                "not_an_oracle": True,
                "o_changed": len(o_list),
                "o_sampled": len(o_sample),
                "o_kind_counts_sampled": dict(o_kinds),
                "o_rows_head": o_rows,
                "a_changed": len(a_list),
                "a_kind_counts": dict(a_kinds),
                "a_rows": a_rows,
                "note": (
                    ".a files are ar archives; uuid/codesig masking may not apply; "
                    "kind reflects byte-region analysis only"
                ),
            },
            indent=2,
        )
        + "\n",
        encoding="utf-8",
    )

    # ---- setup-config / logs / conf contamination ----
    print("contaminants...", flush=True)
    contaminant_globs = {
        "setup-config": [r for r in changed if r.endswith("setup-config")],
        "log": [r for r in changed if r.endswith(".log")],
        "conf": [r for r in changed if r.endswith(".conf")],
        "config": [
            r
            for r in changed
            if r.endswith("/config") or Path(r).name in {"config", "build"}
        ],
        "registration": [r for r in changed if "registration" in Path(r).name],
    }
    contaminant_summary = {}
    for kind, paths_k in contaminant_globs.items():
        rows = []
        eq_norm = 0
        has_store = 0
        has_nonce = 0
        for rel in paths_k:
            ana = analyze_text_contaminant(ORIG / rel, check / rel)
            ana["path"] = rel
            rows.append(ana)
            if ana.get("equal_after_store_nonce_norm"):
                eq_norm += 1
            if ana.get("store_refs_orig") or ana.get("store_refs_check"):
                has_store += 1
            if ana.get("nonces_orig") or ana.get("nonces_check"):
                has_nonce += 1
        # Does any of these appear under final lib/ or bin/?
        under_lib_bin = [
            r for r in paths_k if r.startswith("lib/") or r.startswith("bin/")
        ]
        contaminant_summary[kind] = {
            "changed_count": len(paths_k),
            "equal_after_store_nonce_norm": eq_norm,
            "with_store_refs": has_store,
            "with_nonces": has_nonce,
            "under_final_lib_or_bin": under_lib_bin,
            "rows_head": rows[:30],
        }

    # Final lib/bin contamination: which changed files under lib/ or bin/
    # are not .hi/.o/.a (i.e. configs leaking into install tree)
    final_changed = [
        r
        for r in changed
        if r.startswith("lib/") or r.startswith("bin/")
    ]
    final_by_suffix = Counter(
        ("." + Path(r).name.rsplit(".", 1)[-1]) if "." in Path(r).name else Path(r).name
        for r in final_changed
    )
    (OUT / "contaminants.json").write_text(
        json.dumps(
            {
                "schema_version": 1,
                "kind": "host-measurement",
                "not_an_oracle": True,
                "facts": {
                    "setup_config_changed": contaminant_summary["setup-config"][
                        "changed_count"
                    ],
                    "setup_config_under_lib_bin": contaminant_summary["setup-config"][
                        "under_final_lib_or_bin"
                    ],
                    "log_changed": contaminant_summary["log"]["changed_count"],
                    "log_under_lib_bin": contaminant_summary["log"][
                        "under_final_lib_or_bin"
                    ],
                    "final_lib_bin_changed_count": len(final_changed),
                    "final_lib_bin_by_suffix": dict(final_by_suffix.most_common()),
                },
                "classes": contaminant_summary,
                "hypotheses": [
                    {
                        "id": "H-setup-config-path",
                        "claim": (
                            "setup-config diffs are absolute path / build-dir "
                            "embeddings and do not appear under final lib/bin"
                        ),
                        "status": "to_be_evaluated_from_facts",
                    },
                    {
                        "id": "H-lib-hi-independent",
                        "claim": (
                            "final lib/*.hi diffs are independent of setup-config "
                            "byte content (causal isolation still required)"
                        ),
                        "status": "open",
                    },
                ],
            },
            indent=2,
        )
        + "\n",
        encoding="utf-8",
    )

    wall = time.monotonic() - started
    census["wall_seconds"] = round(wall, 1)
    (OUT / "hi-census-summary.json").write_text(
        json.dumps(census, indent=2) + "\n", encoding="utf-8"
    )

    summary = {
        "hi_primary": dict(primary),
        "parse_ok": len(parse_ok),
        "parse_fail": len(parse_fail),
        "ppr_norm_eq": ppr_norm_eq,
        "paths_primary": dict(paths_primary),
        "macho": dict(macho_kind),
        "o_sampled": dict(o_kinds),
        "a": dict(a_kinds),
        "setup_config": contaminant_summary["setup-config"]["changed_count"],
        "setup_under_lib_bin": len(
            contaminant_summary["setup-config"]["under_final_lib_or_bin"]
        ),
        "wall_seconds": round(wall, 1),
    }
    (OUT / "triage-summary.json").write_text(
        json.dumps(summary, indent=2) + "\n", encoding="utf-8"
    )
    print(json.dumps(summary, indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
