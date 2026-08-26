#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""D7 read-only: hunt MD5 == check Paths_* mi_sr_src_hash values.

No fabricated content variants. No build. No recipe edit.
"""
from __future__ import annotations

import hashlib
import json
import os
import re
import stat
import time
from pathlib import Path

EV = Path(__file__).resolve().parent
OUT = EV / "deep-triage" / "diagnostics-d7"
ORIG = Path("/nix/store/rrrvffhfj1mcdsxc4bbnaz6d5p4h3l0w-ghc-jvm-native-oracle-9.14")
CHECK = Path("/nix/store/mbc1anadgvqxnf2rpl25cxp9rzwq3njm-ghc-jvm-native-oracle-9.14")
CHECK_COPY = Path(
    "/Users/angerman/Projects/zw3rk/jvm-ghc/.cache/forensics/rev47-170000Z/"
    "mbc1anadgvqxnf2rpl25cxp9rzwq3njm-ghc-jvm-native-oracle-9.14"
)
GHC_SRC = Path("/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source")
GHC_REV = "2c2ebfa8a18a017f023d3681efc98e6731281abd"

TARGETS = {
    "569b96ae469fabf37c7da88f942da80b": {
        "label": "Paths_Cabal check mi_sr_src_hash",
        "module": "Paths_Cabal",
    },
    "080a2e0c8d4dfa6316284c6f95158491": {
        "label": "Paths_haddock_api check mi_sr_src_hash",
        "module": "Paths_haddock_api",
    },
}

# Also note known baseline hashes for negative control reporting
KNOWN_BASELINE = {
    "eafa2c921a78178169d018b0f386ab51": "Paths_Cabal.hs preserved / baseline src",
    "f86ae5413fd67d6a5b707e07108c6b52": "Paths_haddock_api.hs preserved / baseline src",
}

# Skip huge/unhelpful binary dirs under ghc-src pin when present
SKIP_DIR_NAMES = {
    ".git",
    "node_modules",
    "__pycache__",
    ".cache",
}


def md5_file(path: Path, bufsize: int = 1 << 20) -> str | None:
    try:
        h = hashlib.md5()
        with path.open("rb") as f:
            while True:
                chunk = f.read(bufsize)
                if not chunk:
                    break
                h.update(chunk)
        return h.hexdigest()
    except OSError as e:
        return None


def walk_hash_tree(root: Path, root_label: str) -> dict:
    """Hash regular files only; do not follow symlinks (followlinks=False)."""
    t0 = time.time()
    stats = {
        "root": str(root),
        "root_label": root_label,
        "exists": root.exists(),
        "symlink_handling": (
            "os.walk(followlinks=False); hash only S_ISREG files; "
            "symlink entries counted but not followed/hashed as the link itself"
        ),
        "regular_files_seen": 0,
        "symlinks_seen": 0,
        "dirs_seen": 0,
        "other_seen": 0,
        "hash_ok": 0,
        "hash_errors": 0,
        "bytes_hashed": 0,
        "matches": {h: [] for h in TARGETS},
        "baseline_control_hits": {h: [] for h in KNOWN_BASELINE},
        "errors_head": [],
    }
    if not root.exists():
        stats["wall_seconds"] = 0.0
        return stats

    for dirpath, dirnames, filenames in os.walk(root, followlinks=False):
        # prune
        dirnames[:] = [d for d in dirnames if d not in SKIP_DIR_NAMES]
        stats["dirs_seen"] += 1
        for name in filenames:
            p = Path(dirpath) / name
            try:
                st = p.lstat()
            except OSError as e:
                stats["hash_errors"] += 1
                if len(stats["errors_head"]) < 20:
                    stats["errors_head"].append({"path": str(p), "error": str(e)})
                continue
            mode = st.st_mode
            if stat.S_ISLNK(mode):
                stats["symlinks_seen"] += 1
                continue
            if not stat.S_ISREG(mode):
                stats["other_seen"] += 1
                continue
            stats["regular_files_seen"] += 1
            digest = md5_file(p)
            if digest is None:
                stats["hash_errors"] += 1
                if len(stats["errors_head"]) < 20:
                    stats["errors_head"].append(
                        {"path": str(p), "error": "read_failed"}
                    )
                continue
            stats["hash_ok"] += 1
            stats["bytes_hashed"] += st.st_size
            try:
                rel = str(p.relative_to(root))
            except ValueError:
                rel = str(p)
            entry = {
                "path": str(p),
                "rel": rel,
                "size": st.st_size,
                "md5": digest,
            }
            if digest in TARGETS:
                stats["matches"][digest].append(entry)
            if digest in KNOWN_BASELINE:
                # keep only a few examples
                if len(stats["baseline_control_hits"][digest]) < 5:
                    stats["baseline_control_hits"][digest].append(entry)

    stats["wall_seconds"] = round(time.time() - t0, 3)
    # compact matches for JSON
    stats["match_counts"] = {h: len(v) for h, v in stats["matches"].items()}
    stats["any_target_match"] = any(stats["match_counts"].values())
    return stats


def search_hash_strings(roots: list[tuple[str, Path]]) -> dict:
    """Search text-ish files for the hex hash strings (not content MD5)."""
    pats = {h: re.compile(re.escape(h)) for h in list(TARGETS) + list(KNOWN_BASELINE)}
    # Also short prefixes for accidental truncation in logs
    text_suffixes = {
        ".log",
        ".txt",
        ".json",
        ".md",
        ".stdout",
        ".stderr",
        ".ndjson",
        ".hs",
        ".h",
        ".c",
        ".cfg",
        ".conf",
        ".rsp",
        ".args",
        ".yml",
        ".yaml",
        ".xml",
        ".html",
    }
    # Also allow extensionless small text names
    allow_names = {
        "supervise.stdout",
        "wrapper.log",
        "AUTHORIZED",
        "nix-build.log",
        "nix-build.stderr.log",
    }
    max_file = 50 * 1024 * 1024  # 50 MiB
    results = {h: [] for h in pats}
    scanned = 0
    skipped_large = 0
    for label, root in roots:
        if not root.exists():
            continue
        for dirpath, dirnames, filenames in os.walk(root, followlinks=False):
            dirnames[:] = [d for d in dirnames if d not in SKIP_DIR_NAMES]
            for name in filenames:
                p = Path(dirpath) / name
                try:
                    st = p.lstat()
                except OSError:
                    continue
                if not stat.S_ISREG(st.st_mode):
                    continue
                if st.st_size > max_file:
                    skipped_large += 1
                    continue
                suf = p.suffix.lower()
                if suf not in text_suffixes and name not in allow_names:
                    # still scan .json/.log under evidence; skip binaries
                    if suf in {".o", ".hi", ".a", ".so", ".dylib", ".jar", ".class"}:
                        continue
                    if suf and suf not in text_suffixes:
                        continue
                try:
                    data = p.read_bytes()
                except OSError:
                    continue
                # skip obvious binary
                if b"\0" in data[:4096]:
                    continue
                scanned += 1
                try:
                    text = data.decode("utf-8", errors="replace")
                except Exception:
                    continue
                for h, cre in pats.items():
                    if cre.search(text):
                        # count occurrences
                        n = len(cre.findall(text))
                        try:
                            rel = str(p.relative_to(root))
                        except ValueError:
                            rel = str(p)
                        results[h].append(
                            {
                                "root_label": label,
                                "path": str(p),
                                "rel": rel,
                                "occurrences": n,
                            }
                        )
    return {
        "files_scanned": scanned,
        "skipped_large": skipped_large,
        "hits": {h: v for h, v in results.items()},
        "hit_counts": {h: len(v) for h, v in results.items()},
    }


def main() -> None:
    t0 = time.time()
    OUT.mkdir(parents=True, exist_ok=True)

    scopes = [
        ("baseline_out", ORIG),
        ("check_out", CHECK),
        ("check_preserved_copy", CHECK_COPY),
        ("ghc_src_pin", GHC_SRC),
        ("evidence_170000Z", EV),
    ]

    tree_results = []
    for label, root in scopes:
        print(f"hashing {label} ...", flush=True)
        res = walk_hash_tree(root, label)
        tree_results.append(res)
        (OUT / f"md5-scan-{label}.json").write_text(
            json.dumps(res, indent=2) + "\n", encoding="utf-8"
        )
        print(
            f"  files={res['regular_files_seen']} matches="
            f"{res['match_counts']} wall={res['wall_seconds']}s",
            flush=True,
        )

    print("searching hash strings in text artifacts ...", flush=True)
    # Bounded: only this mismatch evidence tree + D6 review (not entire oracle/0001/evidence).
    string_hits = search_hash_strings(
        [
            ("evidence_170000Z", EV),
            (
                "evidence_d6_review",
                Path(
                    "/Users/angerman/Projects/zw3rk/jvm-ghc/oracle/0001/evidence/"
                    "2026-08-26T030500Z-0020-rev47-d6-src-hash-characterization-adversarial-review"
                ),
            ),
        ]
    )
    (OUT / "hash-string-search.json").write_text(
        json.dumps(string_hits, indent=2) + "\n", encoding="utf-8"
    )

    # Aggregate absence
    combined_matches = {h: [] for h in TARGETS}
    for res in tree_results:
        for h, hits in res["matches"].items():
            for hit in hits:
                combined_matches[h].append(
                    {"root_label": res["root_label"], **hit}
                )

    facts = [
        f"FACT: Target MD5s are check Paths src hashes — "
        f"Cabal 569b96ae469fabf37c7da88f942da80b; "
        f"haddock 080a2e0c8d4dfa6316284c6f95158491.",
        "FACT: Search hashed regular files only; symlinks not followed "
        "(followlinks=False); symlink entries counted separately.",
        "FACT: No fabricated source variants were generated or hashed.",
    ]
    for h, meta in TARGETS.items():
        n = len(combined_matches[h])
        if n == 0:
            facts.append(
                f"FACT: MD5 {h} ({meta['label']}) — ABSENT from all scanned trees "
                f"(baseline_out, check_out, check_preserved_copy, ghc_src_pin, "
                f"evidence_170000Z)."
            )
        else:
            facts.append(
                f"FACT: MD5 {h} ({meta['label']}) — FOUND {n} file(s): "
                f"{[x['path'] for x in combined_matches[h][:10]]}."
            )

    # string search facts for targets only
    for h in TARGETS:
        hits = string_hits["hits"].get(h, [])
        # filter to meaningful (not only our new d7 files if any)
        facts.append(
            f"FACT: Hex string {h} textual occurrences in scanned text artifacts: "
            f"{len(hits)} file(s)."
        )

    summary = {
        "schema_version": 1,
        "kind": "host-measurement",
        "not_an_oracle": True,
        "diagnostic": "D7",
        "wall_seconds": round(time.time() - t0, 3),
        "targets": TARGETS,
        "known_baseline_control_md5s": KNOWN_BASELINE,
        "scope": {
            "trees": [
                {
                    "label": r["root_label"],
                    "path": r["root"],
                    "regular_files_seen": r["regular_files_seen"],
                    "symlinks_seen": r["symlinks_seen"],
                    "hash_ok": r["hash_ok"],
                    "hash_errors": r["hash_errors"],
                    "bytes_hashed": r["bytes_hashed"],
                    "wall_seconds": r["wall_seconds"],
                    "match_counts": r["match_counts"],
                }
                for r in tree_results
            ],
            "symlink_policy": tree_results[0]["symlink_handling"]
            if tree_results
            else None,
            "skipped_dir_names": sorted(SKIP_DIR_NAMES),
            "fabricated_variants": False,
        },
        "combined_match_counts": {h: len(v) for h, v in combined_matches.items()},
        "combined_matches": combined_matches,
        "any_target_content_match": any(combined_matches[h] for h in TARGETS),
        "absence_conclusion": (
            None
            if any(combined_matches[h] for h in TARGETS)
            else (
                "ABSENT: neither check Paths src-hash MD5 appears as the content "
                "hash of any regular file in baseline out, check out, preserved "
                "check copy, pinned ghc-src, or 170000Z evidence tree."
            )
        ),
        "hash_string_search": {
            "files_scanned": string_hits["files_scanned"],
            "hit_counts": string_hits["hit_counts"],
            "note": (
                "Textual presence of hex digits (e.g. in D6 JSON) is not a "
                "content-MD5 match for a source file."
            ),
        },
        "facts": facts,
        "gates_reminder": {
            "fix_permitted": False,
            "retry_permitted": False,
            "wire20_permitted": False,
            "ac6": False,
        },
        "falsifiable_next_candidates": [
            "D8: bounded compile-time argv/source-path capture on a future "
            "authorized realization (review-gated; not permitted by D7 alone).",
            "D8-alt: read-only analyze whether Cabal/GHC hashed a preprocessor "
            "temp path (cite driver source only; no invented temps).",
        ],
    }
    (OUT / "d7-summary.json").write_text(
        json.dumps(summary, indent=2) + "\n", encoding="utf-8"
    )
    print(json.dumps({"ok": True, "out": str(OUT), "absent": not summary["any_target_content_match"], "wall": summary["wall_seconds"]}))


if __name__ == "__main__":
    main()
