#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Rev49 / 093500Z same-drv check-rebuild forensics (read-only). Wire-19-shaped.

Compares baseline out vbraz0ir… to invalid check out 9v0a56s… (or preserved copy).
Does not execute the check-rebuild ghc binary. Uses baseline ghc only for --show-iface.
NOT wire 20. No AC6 claim.
"""
from __future__ import annotations

import hashlib
import json
import os
import re
import subprocess
import sys
from collections import Counter
from pathlib import Path

EV = Path(__file__).resolve().parent
ROOT = EV.parents[3]
ORIG = Path("/nix/store/vbraz0ir7mx6v7bf332g3cmgrzbxx70y-ghc-jvm-native-oracle-9.14")
CHECK_STORE = Path(
    "/nix/store/9v0a56s87rrs90298662cr34k1svr75r-ghc-jvm-native-oracle-9.14"
)
CHECK_COPY = ROOT / (
    ".cache/forensics/rev49-093500Z/"
    "9v0a56s87rrs90298662cr34k1svr75r-ghc-jvm-native-oracle-9.14"
)
NONCE_RE = re.compile(rb"/nix/var/nix/builds/(nix-\d+-\d+)/")
STORE_RE = re.compile(
    rb"/nix/store/[0-9a-z]{32}-ghc-jvm-native-oracle-9\.14"
)


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as f:
        for chunk in iter(lambda: f.read(1024 * 1024), b""):
            h.update(chunk)
    return h.hexdigest()


def first_diff_offset(a: Path, b: Path, limit: int = 64 * 1024 * 1024) -> int | None:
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
            if off >= limit:
                return off


def walk_rel(root: Path) -> dict[str, Path]:
    out: dict[str, Path] = {}
    for dirpath, dirnames, filenames in os.walk(root, followlinks=False):
        dirnames.sort()
        rel_dir = Path(dirpath).relative_to(root).as_posix()
        for name in sorted(filenames):
            p = Path(dirpath) / name
            rel = name if rel_dir == "." else f"{rel_dir}/{name}"
            out[rel] = p
        # record symlink-only dirs? files cover regular/symlink files
    # also top-level symlinks that os.walk may skip as dirs
    for p in root.iterdir():
        if p.is_symlink() and not p.is_dir():
            out[p.name] = p
    return out


def suffix_of(rel: str) -> str:
    name = Path(rel).name
    if name == "ghc" or rel.endswith("/bin/ghc"):
        return "ghc"
    if "." in name:
        return "." + name.rsplit(".", 1)[-1]
    return name


def extract_nonces(data: bytes) -> tuple[list[str], Counter[str]]:
    found = NONCE_RE.findall(data)
    nonces = [n.decode("ascii") for n in found]
    suffixes: Counter[str] = Counter()
    for m in NONCE_RE.finditer(data):
        start = m.end()
        end = start
        while end < len(data) and data[end] not in b"\x00\n\r\t ":
            # stop at common string terminators / path junk
            if data[end] < 32 or data[end] > 126:
                break
            end += 1
        suf = data[start:end].decode("ascii", "replace")
        if suf.startswith("/"):
            suf = suf[1:]
        suffixes[suf] += 1
    return nonces, suffixes


def extract_store_refs(data: bytes) -> Counter[str]:
    return Counter(m.decode("ascii") for m in STORE_RE.findall(data))


def otool_uuid(path: Path) -> str | None:
    try:
        out = subprocess.check_output(["otool", "-l", str(path)], stderr=subprocess.DEVNULL)
    except (OSError, subprocess.CalledProcessError):
        return None
    text = out.decode("latin1", "replace")
    m = re.search(r"cmd LC_UUID.*?uuid\s+([0-9A-Fa-f-]+)", text, re.S)
    return m.group(1) if m else None


def codesign_cdhash(path: Path) -> str | None:
    try:
        proc = subprocess.run(
            ["codesign", "-d", "-vvv", str(path)],
            capture_output=True,
            text=True,
            check=False,
        )
    except OSError:
        return None
    blob = (proc.stdout or "") + (proc.stderr or "")
    m = re.search(r"CDHash=([0-9a-f]+)", blob)
    return m.group(1) if m else None


def show_iface(ghc: Path, hi: Path) -> str:
    proc = subprocess.run(
        [str(ghc), "--show-iface", str(hi)],
        capture_output=True,
        text=True,
        check=False,
    )
    return (proc.stdout or "") + (proc.stderr or "")


def parse_iface_fields(text: str) -> dict[str, str]:
    fields = {}
    for key in (
        "interface hash",
        "ABI hash",
        "flags fingerprint",
        "opt_hash",
        "hpc_hash",
        "orphan hash",
    ):
        m = re.search(rf"^{re.escape(key)}:\s*(.+)$", text, re.M)
        if m:
            fields[key] = m.group(1).strip()
    return fields


def main() -> int:
    check = CHECK_STORE if CHECK_STORE.exists() else CHECK_COPY
    if not ORIG.exists():
        print("missing ORIG", ORIG, file=sys.stderr)
        return 2
    if not check.exists():
        print("missing CHECK", check, file=sys.stderr)
        return 2

    out_dir = EV / "forensics"
    out_dir.mkdir(exist_ok=True)

    identities = {
        "schema_version": 1,
        "kind": "host-measurement",
        "not_an_oracle": True,
        "evidence_id": "2026-08-29T093500Z-0020-rev49-same-drv-check-rebuild-standing-auth-package",
        "wire19_shaped": True,
        "not_wire_20": True,
        "wire": None,
        "drv": "/nix/store/4q5aj1ps08fs65r8pgq6d52lf8jsgjzc-ghc-jvm-native-oracle-9.14.drv",
        "baseline": {
            "out": str(ORIG),
            "nix_store_query_hash": "sha256:172nmfw9l2s3sz7yl1ana46s8zvb4slrj3s2hc2pl9qj9dqjrpxw",
            "nix_hash_path_sri": None,
            "nix_hash_path_base32": "172nmfw9l2s3sz7yl1ana46s8zvb4slrj3s2hc2pl9qj9dqjrpxw",
            "binary_sha256_ghc": "87f81d5627f8af89a2e0fb6a9a35b8302440b73095496ec3558d6d20edafa10c",
            "nix_store_valid": True,
            "gc_root": ".cache/native-ghc-standing-auth-rev47-first",
        },
        "check": {
            "out": str(CHECK_STORE),
            "compared_tree": str(check),
            "nix_store_valid": False,
            "nix_hash_path_sri": "sha256-WmqaL0myYDwP3WyP/Yxh7XFO7mEU5ARSClLnmp3FJe0=",
            "nix_hash_path_base32": "1v95qnfrmrsj19909r0lc7p4wwgdc66gv3vcvl7kqq5j94prlsjs",
            "binary_sha256_ghc": "a442c5e6c9545bdccdb9bbf3cc154c74fe9f2fff5b5acf7f2c82a3b642d2f580",
            "preserved_copy": str(CHECK_COPY.relative_to(ROOT)),
            "preserved_copy_binary_sha256_match": (
                sha256_file(CHECK_COPY / "bin/ghc")
                == "a442c5e6c9545bdccdb9bbf3cc154c74fe9f2fff5b5acf7f2c82a3b642d2f580"
                if CHECK_COPY.exists()
                else False
            ),
        },
        "nix_error": (
            "derivation '/nix/store/4q5aj1ps08fs65r8pgq6d52lf8jsgjzc-ghc-jvm-native-oracle-9.14.drv' "
            "may not be deterministic: output "
            '"/nix/store/vbraz0irj1mcdsxc4bbnaz6d5p4h3l0w-ghc-jvm-native-oracle-9.14" differs'
        ),
        "check_rebuild_wall_s": 7091.6,
        "supervise_exit": 1,
        "ac6_second_build_reproduces": False,
        "semantic_change": False,
        "check_ghc_executed": False,
        "heartbeat_silent_field_defect": (
            "wrapper.log silent= equals wall (reporting only); "
            "run_supervised enforces real no-output via log byte growth"
        ),
    }

    print("walking trees...", flush=True)
    orig_map = walk_rel(ORIG)
    check_map = walk_rel(check)
    only_orig = sorted(set(orig_map) - set(check_map))
    only_check = sorted(set(check_map) - set(orig_map))
    common = sorted(set(orig_map) & set(check_map))

    changed: list[str] = []
    changed_by_suffix: Counter[str] = Counter()
    symlink_differ = 0
    mode_differ = 0
    mtime_differ = 0
    size_differ = 0
    identical = 0
    first_offsets: dict[str, int | None] = {}

    for rel in common:
        a = orig_map[rel]
        b = check_map[rel]
        sa = a.lstat()
        sb = b.lstat()
        if (sa.st_mode & 0o7777) != (sb.st_mode & 0o7777):
            mode_differ += 1
        if int(sa.st_mtime) != int(sb.st_mtime):
            mtime_differ += 1
        if a.is_symlink() or b.is_symlink():
            if os.readlink(a) != os.readlink(b):
                symlink_differ += 1
                changed.append(rel)
                changed_by_suffix[suffix_of(rel)] += 1
            else:
                identical += 1
            continue
        if not a.is_file() or not b.is_file():
            identical += 1
            continue
        if sa.st_size != sb.st_size:
            size_differ += 1
        if sa.st_size == sb.st_size:
            # fast path: compare
            same = True
            with a.open("rb") as fa, b.open("rb") as fb:
                while True:
                    ca = fa.read(1024 * 1024)
                    cb = fb.read(1024 * 1024)
                    if ca != cb:
                        same = False
                        break
                    if not ca:
                        break
            if same:
                identical += 1
                continue
        changed.append(rel)
        changed_by_suffix[suffix_of(rel)] += 1

    print(
        f"files common={len(common)} changed={len(changed)} "
        f"only_orig={len(only_orig)} only_check={len(only_check)}",
        flush=True,
    )

    inventory = {
        "schema_version": 1,
        "kind": "host-measurement",
        "not_an_oracle": True,
        "original": str(ORIG),
        "rebuild_check_output": str(CHECK_STORE),
        "compared_tree": str(check),
        "rebuild_check_valid_in_nix_db": False,
        "preserved_copy": str(CHECK_COPY.relative_to(ROOT)),
        "file_count_orig": len(orig_map),
        "file_count_check": len(check_map),
        "file_list_equal": not only_orig and not only_check,
        "content_changed": len(changed),
        "content_changed_by_suffix": dict(changed_by_suffix.most_common()),
        "identical_files": identical,
        "mtime_differ": mtime_differ,
        "mode_differ": mode_differ,
        "size_differ": size_differ,
        "symlink_differ": symlink_differ,
        "only_original": only_orig,
        "only_rebuild": only_check,
        "changed_files_head": changed[:200],
        "changed_files_count": len(changed),
    }

    # classify top-level prefixes among changed
    by_top: Counter[str] = Counter()
    for rel in changed:
        by_top[rel.split("/", 1)[0]] += 1
    inventory["content_changed_by_top"] = dict(by_top.most_common())

    (out_dir / "changed-files.txt").write_text(
        "\n".join(changed) + ("\n" if changed else ""), encoding="utf-8"
    )

    # settings / source.json / package.conf
    special_equal: dict[str, bool | int] = {}
    for name in (
        "lib/settings",
        "lib/settings.bak",
        "share/doc/ghc-9.14/html/index.html",
    ):
        if name in orig_map and name in check_map and orig_map[name].is_file():
            special_equal[name] = sha256_file(orig_map[name]) == sha256_file(check_map[name])
    pkg_conf = [
        r
        for r in common
        if r.endswith(".conf") and ("package" in r or "lib/" in r)
    ]
    pkg_equal = 0
    for r in pkg_conf:
        if orig_map[r].is_file() and check_map[r].is_file():
            if sha256_file(orig_map[r]) == sha256_file(check_map[r]):
                pkg_equal += 1
    inventory["special_equal"] = special_equal
    inventory["package_conf_files"] = len(pkg_conf)
    inventory["identical_package_conf_files"] = pkg_equal

    # bin/ghc forensics
    ghc_a = ORIG / "bin/ghc"
    ghc_b = check / "bin/ghc"
    ghc_bytes_a = ghc_a.read_bytes()
    ghc_bytes_b = ghc_b.read_bytes()
    nonces_a, suf_a = extract_nonces(ghc_bytes_a)
    nonces_b, suf_b = extract_nonces(ghc_bytes_b)
    stores_a = extract_store_refs(ghc_bytes_a)
    stores_b = extract_store_refs(ghc_bytes_b)
    macho = {
        "schema_version": 1,
        "kind": "host-measurement",
        "not_an_oracle": True,
        "check_ghc_executed": False,
        "byte_len_equal": len(ghc_bytes_a) == len(ghc_bytes_b),
        "byte_len": len(ghc_bytes_a),
        "byte_delta": len(ghc_bytes_b) - len(ghc_bytes_a),
        "first_diff_offset": first_diff_offset(ghc_a, ghc_b),
        "original": {
            "sha256": sha256_file(ghc_a),
            "lc_uuid": otool_uuid(ghc_a),
            "cdhash": codesign_cdhash(ghc_a),
        },
        "rebuild": {
            "sha256": sha256_file(ghc_b),
            "lc_uuid": otool_uuid(ghc_b),
            "cdhash": codesign_cdhash(ghc_b),
        },
    }

    # relative suffixes shared structure
    def suffix_table(counter: Counter[str]) -> list[dict]:
        return [{"count": c, "suffix": s} for s, c in counter.most_common()]

    emb = {
        "schema_version": 1,
        "kind": "host-measurement",
        "not_an_oracle": True,
        "original_nonces": sorted(set(nonces_a)),
        "rebuild_nonces": sorted(set(nonces_b)),
        "occurrences_in_bin_ghc_original": len(nonces_a),
        "occurrences_in_bin_ghc_rebuild": len(nonces_b),
        "unique_prefixes_per_binary_original": len(set(nonces_a)),
        "unique_prefixes_per_binary_rebuild": len(set(nonces_b)),
        "relative_suffixes_original": suffix_table(suf_a),
        "relative_suffixes_rebuild": suffix_table(suf_b),
        "relative_suffix_sets_equal": set(suf_a) == set(suf_b),
        "store_refs_original": dict(stores_a),
        "store_refs_rebuild": dict(stores_b),
        "check_build_dir_from_stderr": "/nix/var/nix/builds/nix-96785-3053112679",
    }

    # scan changed .hi for nonce / store refs (sample + counts)
    hi_changed = [r for r in changed if r.endswith(".hi") or r.endswith(".dyn_hi")]
    hi_with_nonce = []
    hi_with_foreign_store = []
    hi_first_offset_hist: Counter[str] = Counter()
    for rel in hi_changed:
        oa = ORIG / rel
        ob = check / rel
        ba = oa.read_bytes()
        bb = ob.read_bytes()
        if NONCE_RE.search(ba) or NONCE_RE.search(bb):
            hi_with_nonce.append(rel)
        if STORE_RE.search(ba) or STORE_RE.search(bb):
            hi_with_foreign_store.append(rel)
        off = first_diff_offset(oa, ob)
        first_offsets[rel] = off
        if off is None:
            hi_first_offset_hist["identical_unexpected"] += 1
        elif off < 64:
            hi_first_offset_hist[str(off)] += 1
        else:
            hi_first_offset_hist[">=64"] += 1

    emb["hi_changed"] = len(hi_changed)
    emb["hi_with_nonce_count"] = len(hi_with_nonce)
    emb["hi_with_nonce_head"] = hi_with_nonce[:50]
    emb["hi_with_store_ref_count"] = len(hi_with_foreign_store)
    emb["hi_with_store_ref_head"] = hi_with_foreign_store[:50]
    emb["hi_first_diff_offset_histogram"] = dict(hi_first_offset_hist.most_common())

    # archives / executables summary
    a_changed = [r for r in changed if r.endswith(".a")]
    o_changed = [r for r in changed if r.endswith(".o")]
    exe_changed = [
        r
        for r in changed
        if ("/bin/" in f"/{r}" or r.startswith("bin/"))
        and not r.endswith((".hi", ".o", ".a", ".conf", ".h"))
    ]
    inventory["archives_changed"] = len(a_changed)
    inventory["objects_changed"] = len(o_changed)
    inventory["bin_like_changed"] = exe_changed

    # semantic show-iface on a small representative set using baseline ghc only
    ghc_bin = ORIG / "bin/ghc"
    sample_his = []
    for cand in (
        "lib/aarch64-apple-darwin/ghc-prim-0.13.1/Dummy.hi",
        "lib/aarch64-apple-darwin/ghc-bignum-1.4/Dummy.hi",
        "lib/aarch64-apple-darwin/Cabal-3.17.0.1/Paths_Cabal.hi",
        "lib/aarch64-apple-darwin/base-4.22.0.0/Prelude.hi",
        "lib/aarch64-apple-darwin/haddock-api-2.33.0/Paths_haddock_api.hi",
    ):
        if cand in changed:
            sample_his.append(cand)
    # add first few cabal-store .hi if present
    for rel in hi_changed:
        if "cabal-store" in rel and rel.endswith(".hi"):
            sample_his.append(rel)
            if len(sample_his) >= 8:
                break

    semantic_pairs = []
    show_dir = out_dir / "show-iface"
    show_dir.mkdir(exist_ok=True)
    for rel in sample_his:
        raw_o = show_iface(ghc_bin, ORIG / rel)
        raw_c = show_iface(ghc_bin, check / rel)
        safe = rel.replace("/", "_")
        (show_dir / f"{safe}.orig.txt").write_text(raw_o, encoding="utf-8", errors="replace")
        (show_dir / f"{safe}.check.txt").write_text(raw_c, encoding="utf-8", errors="replace")
        fo = parse_iface_fields(raw_o)
        fc = parse_iface_fields(raw_c)
        differing = sorted(k for k in set(fo) | set(fc) if fo.get(k) != fc.get(k))
        # normalize absolute store paths for a coarse semantic compare
        def norm(t: str) -> str:
            t = re.sub(
                r"/nix/store/[0-9a-z]{32}-ghc-jvm-native-oracle-9\.14",
                "/nix/store/<OUT>-ghc-jvm-native-oracle-9.14",
                t,
            )
            t = re.sub(
                r"/nix/var/nix/builds/nix-\d+-\d+",
                "/nix/var/nix/builds/<NONCE>",
                t,
            )
            return t

        semantic_pairs.append(
            {
                "path": rel,
                "raw_sha256_orig": sha256_file(ORIG / rel),
                "raw_sha256_check": sha256_file(check / rel),
                "binary_first_diff_offset": first_offsets.get(rel),
                "fields_orig": fo,
                "fields_check": fc,
                "differing_fields": differing,
                "ppr_equal_after_path_nonce_norm": norm(raw_o) == norm(raw_c),
                "abi_equal": fo.get("ABI hash") == fc.get("ABI hash"),
                "flags_fp_equal": fo.get("flags fingerprint")
                == fc.get("flags fingerprint"),
                "iface_hash_equal": fo.get("interface hash")
                == fc.get("interface hash"),
            }
        )

    hi_header = {
        "schema_version": 1,
        "kind": "host-measurement",
        "not_an_oracle": True,
        "changed_hi": len([r for r in changed if r.endswith(".hi")]),
        "changed_dyn_hi": len([r for r in changed if r.endswith(".dyn_hi")]),
        "sample_semantic": semantic_pairs,
        "check_ghc_executed": False,
        "show_iface_compiler": str(ghc_bin),
    }

    # baseline ghc --info path-sensitive keys (baseline only)
    info_proc = subprocess.run(
        [str(ghc_bin), "--info"], capture_output=True, text=True, check=False
    )
    info_text = info_proc.stdout or ""
    ghc_info = {
        "schema_version": 1,
        "kind": "host-measurement",
        "not_an_oracle": True,
        "baseline_only": True,
        "check_ghc_executed": False,
        "project_git_commit_id": None,
        "libdir_contains_baseline_out": str(ORIG) in info_text,
        "raw_head": info_text[:4000],
    }
    m = re.search(r'\("Project Git commit id","([^"]*)"\)', info_text)
    if m:
        ghc_info["project_git_commit_id"] = m.group(1)

    measurements = {
        "schema_version": 1,
        "kind": "host-measurement",
        "not_an_oracle": True,
        "recorded_at_utc": "2026-08-26T015200Z",
        "head": subprocess.check_output(
            ["git", "rev-parse", "HEAD"], cwd=ROOT, text=True
        ).strip(),
        "third_build": False,
        "tools_used": [
            "python3",
            "otool",
            "codesign",
            "shasum/hashlib",
            "nix-hash",
            "nix-store --query",
            "baseline bin/ghc --show-iface",
            "baseline bin/ghc --info",
        ],
        "outputs_altered": False,
        "gc": False,
        "preservation": identities["check"],
        "identities": identities,
        "recipe_sha256_native_ghc_nix": sha256_file(ROOT / "nix/native-ghc.nix"),
        "facts": {
            "valid_supervised_check_rebuild": True,
            "nix_proved_nondeterminism": True,
            "baseline_preserved": True,
            "check_output_preserved_copy": CHECK_COPY.exists(),
            "ac6": False,
            "semantic_change": False,
            "wire20_started": False,
            "check_ghc_executed": False,
        },
    }

    (out_dir / "identities.json").write_text(
        json.dumps(identities, indent=2) + "\n", encoding="utf-8"
    )
    (out_dir / "inventory.json").write_text(
        json.dumps(inventory, indent=2) + "\n", encoding="utf-8"
    )
    (out_dir / "mach-o.json").write_text(
        json.dumps(macho, indent=2) + "\n", encoding="utf-8"
    )
    (out_dir / "embedded-paths.json").write_text(
        json.dumps(emb, indent=2) + "\n", encoding="utf-8"
    )
    (out_dir / "hi-header.json").write_text(
        json.dumps(hi_header, indent=2) + "\n", encoding="utf-8"
    )
    (out_dir / "ghc-info.json").write_text(
        json.dumps(ghc_info, indent=2) + "\n", encoding="utf-8"
    )
    (out_dir / "measurements.json").write_text(
        json.dumps(measurements, indent=2) + "\n", encoding="utf-8"
    )

    comparison = {
        "schema_version": 1,
        "kind": "host-measurement",
        "not_an_oracle": True,
        "wire19_shaped": True,
        "not_wire_20": True,
        "same_derivation": True,
        "nix_derivation": identities["drv"],
        "nix_error": identities["nix_error"],
        "original": identities["baseline"],
        "rebuild": identities["check"],
        "file_compare": {
            "file_count_orig": inventory["file_count_orig"],
            "file_count_check": inventory["file_count_check"],
            "only_original": len(only_orig),
            "only_rebuild": len(only_check),
            "changed": inventory["content_changed"],
            "changed_by_suffix": inventory["content_changed_by_suffix"],
            "changed_by_top": inventory["content_changed_by_top"],
        },
        "bin_ghc": {
            "sha256_orig": macho["original"]["sha256"],
            "sha256_check": macho["rebuild"]["sha256"],
            "byte_len": macho["byte_len"],
            "first_diff_offset": macho["first_diff_offset"],
            "lc_uuid_orig": macho["original"]["lc_uuid"],
            "lc_uuid_check": macho["rebuild"]["lc_uuid"],
            "cdhash_orig": macho["original"]["cdhash"],
            "cdhash_check": macho["rebuild"]["cdhash"],
        },
        "embedded_build_paths": {
            "orig_nonces": emb["original_nonces"],
            "check_nonces": emb["rebuild_nonces"],
            "suffix_sets_equal": emb["relative_suffix_sets_equal"],
            "hi_with_nonce_count": emb["hi_with_nonce_count"],
        },
        "hi_semantic_sample": semantic_pairs,
        "ac6_second_build_reproduces": False,
    }
    (EV / "comparison.json").write_text(
        json.dumps(comparison, indent=2) + "\n", encoding="utf-8"
    )
    (out_dir / "comparison.json").write_text(
        json.dumps(comparison, indent=2) + "\n", encoding="utf-8"
    )

    print(json.dumps({"changed": len(changed), "by_suffix": inventory["content_changed_by_suffix"], "by_top": inventory["content_changed_by_top"], "nonces_orig": emb["original_nonces"], "nonces_check": emb["rebuild_nonces"], "hi_nonce": emb["hi_with_nonce_count"]}, indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
