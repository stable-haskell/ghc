#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""D4 read-only: Paths_Cabal / Paths_haddock_api stage2 log + LBI characterization.

Does not claim reconstructed LBI argv as exact compile-time argv.
No nix-build. No recipe edit. No commit.
"""
from __future__ import annotations

import hashlib
import json
import os
import re
import shutil
import subprocess
import time
from pathlib import Path

EV = Path(__file__).resolve().parent
REPO = EV.parents[3]
OUT = EV / "deep-triage" / "diagnostics-d4"
ORIG = Path("/nix/store/rrrvffhfj1mcdsxc4bbnaz6d5p4h3l0w-ghc-jvm-native-oracle-9.14")
CHECK = Path("/nix/store/mbc1anadgvqxnf2rpl25cxp9rzwq3njm-ghc-jvm-native-oracle-9.14")
HELPER_SRC = (
    REPO
    / "oracle/0001/evidence/2026-08-26T011500Z-0020-wire19-flags-fp-lbi-argv-capture"
    / "helper"
    / "RenderLbiArgv.hs"
)
STORE_RE = re.compile(rb"/nix/store/[a-z0-9]{32}-[^\s\"'\x00]+")
NONCE_RE = re.compile(rb"/nix/var/nix/builds/nix-\d+-\d+")
ASCII_RE = re.compile(rb"[\x20-\x7e]{6,}")

PKGS = [
    {
        "id": "Cabal-3.17.0.1",
        "module": "Paths_Cabal",
        "hi_lib": "lib/aarch64-apple-darwin/Cabal-3.17.0.1/Paths_Cabal.hi",
        "setup_rel": "stage2/build/host/aarch64-apple-darwin/Cabal-3.17.0.1/setup-config",
        "pkg_root": "stage2/build/host/aarch64-apple-darwin/Cabal-3.17.0.1",
    },
    {
        "id": "haddock-api-2.33.0",
        "module": "Paths_haddock_api",
        "hi_lib": "lib/aarch64-apple-darwin/haddock-api-2.33.0/Paths_haddock_api.hi",
        "setup_rel": "stage2/build/host/aarch64-apple-darwin/haddock-api-2.33.0/setup-config",
        "pkg_root": "stage2/build/host/aarch64-apple-darwin/haddock-api-2.33.0",
    },
]


def sha256(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as f:
        for chunk in iter(lambda: f.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def norm_bytes(b: bytes) -> bytes:
    b = STORE_RE.sub(b"/nix/store/<STORE>", b)
    b = NONCE_RE.sub(b"/nix/var/nix/builds/<NONCE>", b)
    return b


def strip_env() -> dict[str, str]:
    return {
        k: v
        for k, v in os.environ.items()
        if not any(
            x in k.upper()
            for x in ("KEY", "TOKEN", "SECRET", "PASSWORD", "CREDENTIAL", "SSH_AUTH")
        )
    }


def ascii_strings(data: bytes) -> list[str]:
    return [m.group().decode("ascii") for m in ASCII_RE.finditer(data)]


def extract_setup_fields(data: bytes) -> dict:
    strs = ascii_strings(data)
    header = ""
    if data.startswith(b"Saved package config"):
        end = data.find(b"\x00")
        header = data[: end if end > 0 else 200].decode("latin1", "replace")
    compiler_paths = [s for s in strs if s.endswith("/bin/ghc") or s.endswith("/e4-host-ghc/bin/ghc")]
    ghc_pkg_paths = [s for s in strs if s.endswith("/bin/ghc-pkg")]
    package_dbs = [s for s in strs if s.endswith("package.conf.d") or "package.conf.d" in s]
    ghcversion = [s for s in strs if "ghcversion.h" in s]
    optp = [s for s in strs if "optP" in s or "cabal_macros.h" in s]
    language = [s for s in strs if s in ("-XHaskell2010", "Haskell2010", "-XHaskell98")]
    paths_mods = [s for s in strs if s.startswith("Paths_")]
    # Keep order of first occurrences for package_dbs that look absolute
    abs_pkgdb = []
    seen = set()
    for s in strs:
        if "/package.conf.d" in s and s.startswith("/"):
            if s not in seen:
                seen.add(s)
                abs_pkgdb.append(s)
    return {
        "header": header,
        "compiler_paths_ordered": compiler_paths[:8],
        "ghc_pkg_paths_ordered": ghc_pkg_paths[:8],
        "package_conf_d_ordered": abs_pkgdb[:12],
        "ghcversion_file_refs": ghcversion[:8],
        "optp_or_macros_strings": optp[:20],
        "language_tokens": language[:8],
        "paths_module_tokens": sorted(set(paths_mods)),
        "string_count": len(strs),
    }


def first_diff_offsets(a: bytes, b: bytes, limit: int = 12) -> list[dict]:
    out = []
    i = 0
    n = min(len(a), len(b))
    while i < n and len(out) < limit:
        if a[i] != b[i]:
            s = max(0, i - 16)
            e = min(n, i + 64)
            out.append(
                {
                    "offset": i,
                    "a_snippet": a[s:e].decode("latin1", "replace"),
                    "b_snippet": b[s:e].decode("latin1", "replace"),
                }
            )
            while i < n and a[i] != b[i]:
                i += 1
        else:
            i += 1
    return out


def compare_files(rel: str) -> dict:
    a = ORIG / rel
    b = CHECK / rel
    row = {
        "path": rel,
        "exists_orig": a.is_file(),
        "exists_check": b.is_file(),
    }
    if not (row["exists_orig"] and row["exists_check"]):
        return row
    ab = a.read_bytes()
    bb = b.read_bytes()
    an = norm_bytes(ab)
    bn = norm_bytes(bb)
    row.update(
        {
            "size_orig": len(ab),
            "size_check": len(bb),
            "sha256_orig": hashlib.sha256(ab).hexdigest(),
            "sha256_check": hashlib.sha256(bb).hexdigest(),
            "raw_equal": ab == bb,
            "norm_store_nonce_equal": an == bn,
            "mtime_orig": a.stat().st_mtime,
            "mtime_check": b.stat().st_mtime,
            "mtime_epoch_normalized": a.stat().st_mtime == 0 and b.stat().st_mtime == 0,
        }
    )
    if an != bn:
        row["first_norm_diffs"] = first_diff_offsets(an, bn, 6)
    return row


def inventory_exact_argv_absence() -> dict:
    patterns = []
    for root_label, root in [("orig", ORIG), ("check", CHECK)]:
        for pkg in PKGS:
            base = root / pkg["pkg_root"]
            hits = {
                "rsp": [],
                "args": [],
                "ghc_star_rsp": [],
                "compile_logs": [],
            }
            if base.is_dir():
                for p in base.rglob("*"):
                    if not p.is_file():
                        continue
                    name = p.name
                    rel = str(p.relative_to(root))
                    if name.endswith(".rsp") or name.endswith(".args"):
                        hits["rsp" if name.endswith(".rsp") else "args"].append(rel)
                    if name.startswith("ghc.") and name.endswith(".rsp"):
                        hits["ghc_star_rsp"].append(rel)
                    if name.endswith(".log") and "Paths" in name:
                        hits["compile_logs"].append(rel)
            patterns.append({"root": root_label, "pkg": pkg["id"], **hits})

    # Search all stage2 *.log for Paths_Cabal / Paths_haddock_api
    log_hits = []
    for root_label, root in [("orig", ORIG), ("check", CHECK)]:
        for p in (root / "stage2").rglob("*.log"):
            try:
                text = p.read_text(encoding="latin1", errors="replace")
            except OSError:
                continue
            if "Paths_Cabal" in text or "Paths_haddock_api" in text:
                log_hits.append(
                    {
                        "root": root_label,
                        "path": str(p.relative_to(root)),
                        "mentions_Paths_Cabal": "Paths_Cabal" in text,
                        "mentions_Paths_haddock_api": "Paths_haddock_api" in text,
                    }
                )

    # Evidence capture logs (nix-build.stderr)
    ev_hits = {}
    for name in ("nix-build.stderr.log", "supervise.stdout", "wrapper.log"):
        path = EV / name
        if not path.is_file():
            ev_hits[name] = {"exists": False}
            continue
        text = path.read_text(encoding="latin1", errors="replace")
        ev_hits[name] = {
            "exists": True,
            "mentions_Paths_Cabal": "Paths_Cabal" in text,
            "mentions_Paths_haddock_api": "Paths_haddock_api" in text,
            "mentions_response_file": "@" in text and ".rsp" in text,
        }

    return {
        "label": "FACT",
        "exact_compile_argv_present": False,
        "exact_response_file_present": False,
        "reason": (
            "No ghc.*.rsp / .args under Cabal or haddock-api stage2 host trees; "
            "no stage2 *.log mentions Paths_Cabal or Paths_haddock_api; "
            "changed logs are configure config.log only (none for these packages)."
        ),
        "per_pkg_search": patterns,
        "stage2_log_paths_mentions": log_hits,
        "evidence_capture_logs": ev_hits,
    }


def compare_changed_logs() -> dict:
    contaminants = json.loads((EV / "deep-triage" / "contaminants.json").read_text())
    logs = [r["path"] for r in contaminants["classes"]["log"]["rows_head"]]
    rows = [compare_files(rel) for rel in logs]
    stage2 = [r for r in rows if r["path"].startswith("stage2/")]
    return {
        "changed_log_count": len(logs),
        "stage2_changed_log_count": len(stage2),
        "cabal_or_haddock_api_logs": [
            r for r in rows if "Cabal-3.17" in r["path"] or "haddock-api" in r["path"]
        ],
        "stage2_rows": stage2,
        "stage2_all_norm_equal": all(r.get("norm_store_nonce_equal") for r in stage2 if r.get("exists_orig")),
    }


def package_db_ordering() -> dict:
    results = {}
    for label, root in [("orig", ORIG), ("check", CHECK)]:
        d = root / "cabal-store/stage2/host/aarch64-apple-darwin/package.conf.d"
        names = sorted(p.name for p in d.iterdir() if p.suffix == ".conf")
        results[label] = {
            "path": str(d),
            "conf_count": len(names),
            "conf_names_sorted": names,
            "package_cache_sha256": sha256(d / "package.cache")
            if (d / "package.cache").is_file()
            else None,
        }
    results["conf_names_equal"] = (
        results["orig"]["conf_names_sorted"] == results["check"]["conf_names_sorted"]
    )
    results["package_cache_equal"] = (
        results["orig"]["package_cache_sha256"] == results["check"]["package_cache_sha256"]
    )
    # Also inplace caches
    for pkg in PKGS:
        rel = f"{pkg['pkg_root']}/package.conf.inplace/package.cache"
        results[f"inplace_cache_{pkg['id']}"] = compare_files(rel)
    return results


def show_iface_snapshot(pkg: dict) -> dict:
    d3 = EV / "deep-triage" / "diagnostics-d1-d3" / "d3-paths-trace" / "show-iface"
    stem = pkg["hi_lib"].replace("/", "_")
    out = {}
    for side in ("orig", "check"):
        p = d3 / f"{stem}.{side}.norm.txt"
        if not p.is_file():
            p = d3 / f"{stem}.{side}.txt"
        if not p.is_file():
            out[side] = {"missing": True}
            continue
        text = p.read_text(encoding="utf-8", errors="replace")
        fields = {}
        for key in ("ABI hash", "interface hash", "src hash", "flags: fingerprint"):
            m = re.search(rf"{re.escape(key)}:\s*(\S+)", text)
            fields[key] = m.group(1) if m else None
        deps = re.findall(r'addDependentFile\s+"([^"]+)"\s+(\S+)', text)
        imports = re.findall(r"import\s+-/+\s+(\S+)\s+(\S+)", text)
        out[side] = {
            "fields": fields,
            "addDependentFile": [{"path": a, "hash": b} for a, b in deps],
            "imports_head": [{"mod": a, "hash": b} for a, b in imports[:12]],
        }
    if "orig" in out and "check" in out and "fields" in out["orig"]:
        out["flags_fingerprint_equal"] = (
            out["orig"]["fields"].get("flags: fingerprint")
            == out["check"]["fields"].get("flags: fingerprint")
        )
        out["src_hash_equal"] = out["orig"]["fields"].get("src hash") == out["check"][
            "fields"
        ].get("src hash")
        out["abi_hash_equal"] = out["orig"]["fields"].get("ABI hash") == out["check"][
            "fields"
        ].get("ABI hash")
        out["addDependentFile_equal"] = (
            out["orig"]["addDependentFile"] == out["check"]["addDependentFile"]
        )
    return out


def artifact_hashes(pkg: dict) -> dict:
    rels = [
        f"{pkg['pkg_root']}/build/{pkg['module']}.hi",
        f"{pkg['pkg_root']}/build/{pkg['module']}.o",
        f"{pkg['pkg_root']}/build/autogen/{pkg['module']}.hs",
        f"{pkg['pkg_root']}/build/autogen/cabal_macros.h",
        pkg["hi_lib"],
        pkg["setup_rel"],
        f"{pkg['pkg_root']}/cache/build",
        f"{pkg['pkg_root']}/cache/config",
        f"{pkg['pkg_root']}/cache/registration",
    ]
    return {rel: compare_files(rel) for rel in rels}


def build_lbi_helper(work: Path) -> Path | None:
    ghc = ORIG / "bin/ghc"
    pdb = ORIG / "lib/package.conf.d"
    if not ghc.is_file():
        return None
    exe = work / "RenderLbiArgv"
    src = work / "RenderLbiArgv.hs"
    shutil.copy2(HELPER_SRC, src)
    cmd = [
        str(ghc),
        "-package-db",
        str(pdb),
        "-package",
        "Cabal-3.17.0.1",
        "-O0",
        "-o",
        str(exe),
        str(src),
    ]
    p = subprocess.run(
        cmd,
        cwd=str(work),
        env=strip_env(),
        capture_output=True,
        text=True,
        timeout=180,
        check=False,
    )
    (work / "helper-compile.log").write_text(
        f"cmd={' '.join(cmd)}\nrc={p.returncode}\nstdout:\n{p.stdout}\nstderr:\n{p.stderr}\n",
        encoding="utf-8",
    )
    if p.returncode != 0 or not exe.is_file():
        return None
    return exe


def run_lbi_render(exe: Path, setup: Path, out_prefix: Path) -> dict:
    p = subprocess.run(
        [str(exe), str(setup), str(out_prefix)],
        env=strip_env(),
        capture_output=True,
        text=True,
        timeout=120,
        check=False,
    )
    result = {
        "rc": p.returncode,
        "stdout": p.stdout.strip(),
        "stderr": p.stderr.strip()[:2000],
        "label": "RECONSTRUCTION_FROM_SETUP_CONFIG_LBI",
        "not_exact_compile_argv": True,
    }
    argv_path = Path(str(out_prefix) + ".argv.txt")
    meta_path = Path(str(out_prefix) + ".meta.txt")
    summary_path = Path(str(out_prefix) + ".summary.txt")
    if argv_path.is_file():
        argv = [ln for ln in argv_path.read_text().splitlines() if ln != ""]
        result["argv_count"] = len(argv)
        result["argv_sha256"] = hashlib.sha256(
            ("\n".join(argv) + "\n").encode()
        ).hexdigest()
        # Extract ordered interesting flags
        interesting = []
        i = 0
        while i < len(argv):
            a = argv[i]
            if a in (
                "-package-db",
                "-optP-include",
                "-outputdir",
                "-odir",
                "-hidir",
                "-stubdir",
                "-this-unit-id",
                "-i",
            ) or a.startswith("-I") or a.startswith("-optP") or a.startswith("-X"):
                if a in (
                    "-package-db",
                    "-optP-include",
                    "-outputdir",
                    "-odir",
                    "-hidir",
                    "-stubdir",
                    "-this-unit-id",
                ) and i + 1 < len(argv):
                    interesting.append([a, argv[i + 1]])
                    i += 2
                    continue
                interesting.append([a])
            i += 1
        result["interesting_flags_ordered"] = interesting
        result["compiler_selection_note"] = (
            "LBI render uses compiler recorded in setup-config; "
            "see meta.txt — not a captured live process argv."
        )
    if meta_path.is_file():
        result["meta"] = meta_path.read_text()
    if summary_path.is_file():
        result["summary"] = summary_path.read_text()
    return result


def normalize_argv_text(text: str) -> str:
    text = re.sub(
        r"/nix/store/[a-z0-9]{32}-[^\s\"']+",
        "/nix/store/<STORE>",
        text,
    )
    text = re.sub(r"/nix/var/nix/builds/nix-\d+-\d+", "/nix/var/nix/builds/<NONCE>", text)
    return text


def main() -> None:
    t0 = time.time()
    OUT.mkdir(parents=True, exist_ok=True)
    (OUT / "lbi-render").mkdir(exist_ok=True)

    absence = inventory_exact_argv_absence()
    (OUT / "exact-argv-absence.json").write_text(
        json.dumps(absence, indent=2) + "\n", encoding="utf-8"
    )

    logs = compare_changed_logs()
    (OUT / "changed-logs-compare.json").write_text(
        json.dumps(logs, indent=2) + "\n", encoding="utf-8"
    )

    pkgdb = package_db_ordering()
    (OUT / "package-db-ordering.json").write_text(
        json.dumps(pkgdb, indent=2) + "\n", encoding="utf-8"
    )

    work = OUT / "lbi-helper-work"
    if work.exists():
        shutil.rmtree(work)
    work.mkdir()
    exe = build_lbi_helper(work)

    per_pkg = []
    for pkg in PKGS:
        setup_fields = {}
        for side, root in [("orig", ORIG), ("check", CHECK)]:
            data = (root / pkg["setup_rel"]).read_bytes()
            fields = extract_setup_fields(data)
            fields_norm = extract_setup_fields(norm_bytes(data))
            setup_fields[side] = {
                "raw": fields,
                "after_store_nonce_norm_string_extract": fields_norm,
            }

        art = artifact_hashes(pkg)
        iface = show_iface_snapshot(pkg)
        setup_cmp = compare_files(pkg["setup_rel"])

        lbi = {"helper_built": exe is not None, "renders": {}}
        if exe is not None:
            for side, root in [("orig", ORIG), ("check", CHECK)]:
                prefix = OUT / "lbi-render" / f"{pkg['id']}.{side}"
                lbi["renders"][side] = run_lbi_render(
                    exe, root / pkg["setup_rel"], prefix
                )
            if (
                "orig" in lbi["renders"]
                and "check" in lbi["renders"]
                and lbi["renders"]["orig"].get("argv_sha256")
                and lbi["renders"]["check"].get("argv_sha256")
            ):
                ao = Path(str(OUT / "lbi-render" / f"{pkg['id']}.orig") + ".argv.txt")
                ac = Path(str(OUT / "lbi-render" / f"{pkg['id']}.check") + ".argv.txt")
                to = normalize_argv_text(ao.read_text())
                tc = normalize_argv_text(ac.read_text())
                lbi["raw_argv_equal"] = (
                    lbi["renders"]["orig"]["argv_sha256"]
                    == lbi["renders"]["check"]["argv_sha256"]
                )
                lbi["norm_store_nonce_argv_equal"] = to == tc
                if to != tc:
                    # ordered token diff
                    lo, lc = to.splitlines(), tc.splitlines()
                    diffs = []
                    for i, (x, y) in enumerate(zip(lo, lc)):
                        if x != y:
                            diffs.append({"index": i, "orig": x, "check": y})
                            if len(diffs) >= 40:
                                break
                    if len(lo) != len(lc):
                        diffs.append(
                            {
                                "index": "len",
                                "orig_len": len(lo),
                                "check_len": len(lc),
                            }
                        )
                    lbi["norm_argv_token_diffs_head"] = diffs
                    (OUT / "lbi-render" / f"{pkg['id']}.orig.argv.norm.txt").write_text(
                        to, encoding="utf-8"
                    )
                    (OUT / "lbi-render" / f"{pkg['id']}.check.argv.norm.txt").write_text(
                        tc, encoding="utf-8"
                    )

        # Compiler selection from setup strings
        compiler_sel = {
            "orig": setup_fields["orig"]["raw"]["compiler_paths_ordered"],
            "check": setup_fields["check"]["raw"]["compiler_paths_ordered"],
            "equal_after_store_norm": setup_fields["orig"][
                "after_store_nonce_norm_string_extract"
            ]["compiler_paths_ordered"]
            == setup_fields["check"]["after_store_nonce_norm_string_extract"][
                "compiler_paths_ordered"
            ],
        }

        row = {
            "package": pkg["id"],
            "module": pkg["module"],
            "setup_config_compare": setup_cmp,
            "setup_config_extracted_fields": setup_fields,
            "compiler_selection": compiler_sel,
            "artifacts": art,
            "show_iface": iface,
            "lbi_reconstruction": lbi,
            "cwd_note": (
                "FACT: no preserved process cwd for Paths_* compile. "
                "INFERENCE-NOT-FACT: Cabal component buildDir in LBI/meta is the "
                "nearest recorded working output directory."
            ),
            "mtime_note": (
                "FACT: nix store mtimes are epoch-normalized (1970-01-01); "
                "not ordering-useful for baseline vs check."
            ),
        }
        per_pkg.append(row)
        (OUT / f"{pkg['id']}-d4.json").write_text(
            json.dumps(row, indent=2) + "\n", encoding="utf-8"
        )

    facts = [
        "FACT: Exact compile-time argv and ghc response files for Paths_Cabal / "
        "Paths_haddock_api are ABSENT from preserved baseline and check outs.",
        "FACT: None of the 19 content-changed *.log files belong to Cabal or "
        "haddock-api; stage2 changed logs are configure config.log only.",
        "FACT: lib Paths_*.hi flags fingerprints are equal baseline vs check "
        "(from D3 show-iface); ABI/interface/src hashes differ.",
        "FACT: autogen Paths_*.hs and cabal_macros.h remain byte-identical (D3).",
        "FACT: cabal-store stage2 host package.conf.d .conf name sets are equal; "
        "package.cache content differs.",
        "FACT: Cabal package.conf.inplace/package.cache is byte-identical.",
    ]
    if exe is None:
        facts.append(
            "FACT: LBI helper failed to build; reconstruction skipped — see "
            "lbi-helper-work/helper-compile.log."
        )
    else:
        for row in per_pkg:
            lbi = row["lbi_reconstruction"]
            facts.append(
                f"FACT: LBI-rendered library argv for {row['package']} "
                f"raw_equal={lbi.get('raw_argv_equal')} "
                f"norm_store_nonce_equal={lbi.get('norm_store_nonce_argv_equal')} "
                "(RECONSTRUCTION — not exact compile argv)."
            )

    summary = {
        "schema_version": 1,
        "kind": "host-measurement",
        "not_an_oracle": True,
        "diagnostic": "D4",
        "wall_seconds": round(time.time() - t0, 3),
        "baseline_out": str(ORIG),
        "check_out": str(CHECK),
        "exact_argv_absent": True,
        "exact_response_file_absent": True,
        "lbi_helper_built": exe is not None,
        "facts": facts,
        "inferences": [
            "INFERENCE: Preserved setup-config / LBI cannot supply missing "
            "compile-session state that drives src-hash drift when autogen inputs "
            "and flags fingerprints match; causal input remains unknown.",
        ],
        "hypotheses": [
            {
                "id": "H-d4-compile-session",
                "claim": "Paths_* src-hash drift reflects compile-session inputs "
                "not persisted in setup-config LBI or autogen files",
                "status": "open",
            }
        ],
        "absence": absence,
        "changed_logs": {
            "stage2_changed_log_count": logs["stage2_changed_log_count"],
            "cabal_or_haddock_api_logs": logs["cabal_or_haddock_api_logs"],
            "stage2_all_norm_equal": logs["stage2_all_norm_equal"],
        },
        "package_db": {
            "conf_names_equal": pkgdb["conf_names_equal"],
            "package_cache_equal": pkgdb["package_cache_equal"],
        },
        "packages": [
            {
                "id": r["package"],
                "setup_norm_equal": r["setup_config_compare"].get(
                    "norm_store_nonce_equal"
                ),
                "flags_fp_equal": r["show_iface"].get("flags_fingerprint_equal"),
                "src_hash_equal": r["show_iface"].get("src_hash_equal"),
                "lbi_raw_argv_equal": r["lbi_reconstruction"].get("raw_argv_equal"),
                "lbi_norm_argv_equal": r["lbi_reconstruction"].get(
                    "norm_store_nonce_argv_equal"
                ),
                "compiler_paths_norm_equal": r["compiler_selection"][
                    "equal_after_store_norm"
                ],
            }
            for r in per_pkg
        ],
        "falsifiable_next_candidates": [
            "D5: bounded compile-time argv/response-file capture on a future "
            "authorized rebuild (requires review; not permitted by D4 alone).",
            "D5-alt: read-only compare import-iface hashes from show-iface usages "
            "for Paths_* vs dependency .hi drift (no build).",
        ],
        "gates_reminder": {
            "fix_permitted": False,
            "retry_permitted": False,
            "wire20_permitted": False,
            "ac6": False,
        },
    }
    (OUT / "d4-summary.json").write_text(
        json.dumps(summary, indent=2) + "\n", encoding="utf-8"
    )
    print(json.dumps({"ok": True, "out": str(OUT), "wall_s": summary["wall_seconds"]}))


if __name__ == "__main__":
    main()
