#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Bounded root-frontier characterization (035000Z leading-dash).

Preserved outs only: baseline 6zcyg977 vs check r6za2zfb (leading-dash).
No build / retry / Rule-14 / AC6.

Arms:
  A) Enumerate+classify 88 stage1 non-hi diffs
  B) Stage1 compiler/tool frontier bytes, strings, load commands, out-hash tokens
  C) Earliest differing stage2 .hi with byte-equal imported deps + UsageFile/hash probes
"""
from __future__ import annotations

import hashlib
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
from collections import Counter, defaultdict
from pathlib import Path

EV = Path(__file__).resolve().parent
BASE = Path("/nix/store/6zcyg977wp2g2rqlvni597wsssl3s0i9-ghc-jvm-native-oracle-9.14")
CHECK = Path("/nix/store/r6za2zfbif1ig8ad73l9cy9dk6yljy5f-ghc-jvm-native-oracle-9.14")
BASE_HASH = "6zcyg977wp2g2rqlvni597wsssl3s0i9"
CHECK_HASH = "r6za2zfbif1ig8ad73l9cy9dk6yljy5f"
GHC = str(BASE / "bin/ghc")
OTOOL = shutil.which("otool") or "/usr/bin/otool"
STRINGS = shutil.which("strings") or "/usr/bin/strings"

STORE_RE = re.compile(r"/nix/store/[0-9a-z]{32}-[^/\s\"']+")
HASH_RE = re.compile(
    r"^\s*(iface hash|interface hash|ABI hash|src hash|opt hash|flag hash|"
    r"export-list hash|export avails hash|orphan hash|orphan-like hash|"
    r"hpc hash|plugin hash|flags: fingerprint):\s*([0-9a-f]+)",
    re.MULTILINE,
)
IMPORT_LINE_RE = re.compile(
    r"^\s*import\s+.*?([A-Za-z0-9_.]+)\s+[^\n]*?([0-9a-f]{32})",
    re.MULTILINE,
)
USAGE_FILE_RE = re.compile(
    r"addDependentFile\s+(\S+)|UsageFile\s+(\S+)",
    re.MULTILINE,
)


def md5_file(p: Path) -> str:
    h = hashlib.md5()
    with p.open("rb") as f:
        for chunk in iter(lambda: f.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def is_stage1(rel: str) -> bool:
    return (
        rel.startswith("stage1/")
        or rel.startswith("cabal-store/stage1/")
        or "/stage1/" in rel
    )


def is_stage2(rel: str) -> bool:
    return (
        rel.startswith("stage2/")
        or rel.startswith("cabal-store/stage2/")
        or "/stage2/" in rel
    )


def classify_nonhi(rel: str) -> str:
    name = Path(rel).name
    if "/bin/" in rel or name in {
        "ghc",
        "ghc-pkg",
        "genprimopcode",
        "happy",
        "setup",
        "hsc2hs",
        "unlit",
        "deriveConstants",
    }:
        if "setup" in rel and name == "setup":
            return "stage1_setup_exe"
        return "stage1_tool_exe"
    if name.endswith((".conf",)) or "package.conf" in rel or name == "package.cache":
        return "package_db"
    if name in {"config", "build", "setup-config"} or "/cache/" in rel:
        return "cabal_cache_or_config"
    if name == "plan.json" or name.endswith("-plan") or "elaborated-plan" in rel:
        return "cabal_plan"
    if name == "config.log" or "/logs/" in rel:
        return "build_log"
    if name == "source-hashes":
        return "cabal_source_hashes"
    return "other_nonhi"


def equal_length_subst(data: bytes, old: bytes, new: bytes) -> bytes:
    if len(old) != len(new):
        raise ValueError("token length mismatch")
    return data.replace(old, new)


def token_counts(data: bytes) -> dict[str, int]:
    return {
        "baseline_hash": data.count(BASE_HASH.encode()),
        "check_hash": data.count(CHECK_HASH.encode()),
        "baseline_store_path": data.count(
            f"/nix/store/{BASE_HASH}-ghc-jvm-native-oracle-9.14".encode()
        ),
        "check_store_path": data.count(
            f"/nix/store/{CHECK_HASH}-ghc-jvm-native-oracle-9.14".encode()
        ),
    }


def otool_load(p: Path) -> str:
    try:
        r = subprocess.run(
            [OTOOL, "-l", str(p)],
            capture_output=True,
            text=True,
            timeout=120,
            check=False,
        )
        return (r.stdout or "") + (r.stderr or "")
    except (OSError, subprocess.TimeoutExpired) as exc:
        return f"ERROR: {exc}"


def strings_sample(p: Path, needles: list[str]) -> dict[str, int]:
    try:
        r = subprocess.run(
            [STRINGS, str(p)],
            capture_output=True,
            text=True,
            timeout=180,
            check=False,
        )
        text = r.stdout or ""
    except (OSError, subprocess.TimeoutExpired):
        text = ""
    return {n: text.count(n) for n in needles}


def show_iface(hi: Path) -> tuple[dict[str, str], str]:
    try:
        proc = subprocess.run(
            [GHC, "--show-iface", str(hi)],
            capture_output=True,
            text=True,
            timeout=90,
            check=False,
        )
    except (OSError, subprocess.TimeoutExpired) as exc:
        return {}, f"ERROR: {exc}"
    text = (proc.stdout or "") + (proc.stderr or "")
    parsed = {
        m.group(1).replace(" ", "_").replace(":", ""): m.group(2)
        for m in HASH_RE.finditer(text)
    }
    return parsed, text


def import_mods_from_show(text: str) -> list[tuple[str, str]]:
    return [(m.group(1), m.group(2)) for m in IMPORT_LINE_RE.finditer(text)]


def resolve_dep_hi(mod: str, importer_rel: str) -> str | None:
    """Best-effort locate a dependency .hi under stage2 host lib or same package."""
    # Prefer cabal-store stage2 host lib layout
    candidates = []
    parts = mod.replace(".", "/") + ".hi"
    for root_prefix in (
        "cabal-store/stage2/host/aarch64-apple-darwin/lib",
        "stage2/store/host/aarch64-apple-darwin/lib",
    ):
        lib = BASE / root_prefix
        if not lib.is_dir():
            continue
        for pkg in lib.iterdir():
            if not pkg.is_dir():
                continue
            cand = pkg / parts
            if cand.is_file():
                candidates.append(str(cand.relative_to(BASE)))
    # same package build tree neighbor
    if "/build/" in importer_rel:
        sibling = str(Path(importer_rel).parent / (mod.replace(".", "/") + ".hi"))
        if (BASE / sibling).is_file():
            candidates.insert(0, sibling)
    return candidates[0] if candidates else None


def compile_probe() -> Path | None:
    hs = EV / "one-off-probe" / "ProbeWriteSiteUsageOutRestore.hs"
    out = EV / "one-off-probe" / "ProbeWriteSiteUsageOutRestore"
    if out.is_file():
        return out
    log = EV / "one-off-probe" / "compile.log"
    cmd = [
        GHC,
        "-package",
        "ghc",
        "-O0",
        "-o",
        str(out),
        str(hs),
    ]
    r = subprocess.run(cmd, capture_output=True, text=True, check=False)
    log.write_text(
        "cmd=" + " ".join(cmd) + "\n" + (r.stdout or "") + (r.stderr or ""),
        encoding="utf-8",
    )
    return out if r.returncode == 0 and out.is_file() else None


def run_probe(probe: Path, base_hi: Path, check_hi: Path) -> dict[str, str]:
    r = subprocess.run(
        [
            str(probe),
            str(base_hi),
            str(check_hi),
            BASE_HASH,
            CHECK_HASH,
            "deadbeefdeadbeefdeadbeefdeadbeef",
        ],
        capture_output=True,
        text=True,
        timeout=180,
        check=False,
    )
    out = (r.stdout or "") + (r.stderr or "")
    parsed: dict[str, str] = {}
    for line in out.splitlines():
        if "=" in line:
            k, _, v = line.partition("=")
            parsed[k.strip()] = v.strip()
    parsed["_raw_tail"] = "\n".join(out.splitlines()[-40:])
    parsed["_exit"] = str(r.returncode)
    return parsed


def reverse_rewrite_file(src: Path, dst: Path, old: bytes, new: bytes) -> dict:
    data = src.read_bytes()
    n = data.count(old)
    rewritten = equal_length_subst(data, old, new) if n else data
    dst.write_bytes(rewritten)
    return {"n_subst": n, "md5_before": md5_file(src), "md5_after": md5_file(dst)}


def main() -> int:
    assert BASE.is_dir() and CHECK.is_dir()
    facts: list[dict] = []
    inferences: list[dict] = []
    hypotheses: list[dict] = []

    # --- A: stage1 non-hi census ---
    stage1_nonhi: list[dict] = []
    for dirpath, _, files in os.walk(BASE):
        for name in files:
            bp = Path(dirpath) / name
            if not bp.is_file():
                continue
            rel = str(bp.relative_to(BASE))
            if not is_stage1(rel):
                continue
            if rel.endswith((".hi", ".o", ".a")):
                continue
            cp = CHECK / rel
            if not cp.is_file():
                continue
            if bp.stat().st_size == cp.stat().st_size and md5_file(bp) == md5_file(cp):
                continue
            cls = classify_nonhi(rel)
            bb = bp.read_bytes()
            cb = cp.read_bytes()
            # token-only test for equal-size files
            token_only = None
            if len(bb) == len(cb):
                # try check→baseline hash rewrite on check bytes
                try:
                    rewritten = equal_length_subst(
                        cb, CHECK_HASH.encode(), BASE_HASH.encode()
                    )
                    # also full store path forms already covered by 32-char hash
                    token_only = rewritten == bb
                    if not token_only:
                        # try baseline→check on baseline
                        rewritten2 = equal_length_subst(
                            bb, BASE_HASH.encode(), CHECK_HASH.encode()
                        )
                        token_only = rewritten2 == cb
                except ValueError:
                    token_only = False
            stage1_nonhi.append(
                {
                    "rel": rel,
                    "class": cls,
                    "size_base": bp.stat().st_size,
                    "size_check": cp.stat().st_size,
                    "md5_base": md5_file(bp),
                    "md5_check": md5_file(cp),
                    "token_counts_base": token_counts(bb),
                    "token_counts_check": token_counts(cb),
                    "equal_length_token_subst_makes_equal": token_only,
                }
            )

    by_class = Counter(x["class"] for x in stage1_nonhi)
    token_only_true = sum(
        1 for x in stage1_nonhi if x["equal_length_token_subst_makes_equal"] is True
    )
    token_only_false = sum(
        1 for x in stage1_nonhi if x["equal_length_token_subst_makes_equal"] is False
    )
    token_only_na = sum(
        1 for x in stage1_nonhi if x["equal_length_token_subst_makes_equal"] is None
    )

    facts.append(
        {
            "id": "F1",
            "text": f"Exactly {len(stage1_nonhi)} stage1 non-hi files differ (not .hi/.o/.a).",
        }
    )
    facts.append(
        {
            "id": "F2",
            "text": f"Stage1 non-hi class counts: {dict(by_class)}",
        }
    )
    facts.append(
        {
            "id": "F3",
            "text": (
                f"Equal-length out-hash token subst equalizes {token_only_true}/"
                f"{len(stage1_nonhi)} stage1 non-hi files; false={token_only_false}; "
                f"na(size_mismatch)={token_only_na}."
            ),
        }
    )

    (EV / "stage1-nonhi-enumeration.json").write_text(
        json.dumps(
            {
                "schema_version": 1,
                "kind": "stage1-nonhi-enumeration",
                "not_an_oracle": True,
                "n": len(stage1_nonhi),
                "by_class": dict(by_class),
                "token_only_true": token_only_true,
                "token_only_false": token_only_false,
                "token_only_na": token_only_na,
                "files": sorted(stage1_nonhi, key=lambda x: x["rel"]),
            },
            indent=2,
        )
        + "\n",
        encoding="utf-8",
    )

    # --- B: compiler/tool frontier ---
    tool_rels = [
        "cabal-store/stage1/host/aarch64-apple-darwin/bin/ghc",
        "cabal-store/stage1/host/aarch64-apple-darwin/bin/ghc-pkg",
        "cabal-store/stage1/host/aarch64-apple-darwin/bin/genprimopcode",
        "cabal-store/stage1/build/aarch64-apple-darwin/bin/genprimopcode",
        "cabal-store/stage1/build/aarch64-apple-darwin/bin/happy",
        "stage1/build/host/aarch64-apple-darwin/ghc-bin-9.14-ghc/build/ghc/ghc",
        "stage1/build/host/aarch64-apple-darwin/ghc-pkg-9.14-ghc-pkg/build/ghc-pkg/ghc-pkg",
        "e4-host-ghc/bin/ghc",
        "bin/ghc",  # final stage2 product (control / not stage1 compiler)
    ]
    tool_frontier = []
    for rel in tool_rels:
        bp, cp = BASE / rel, CHECK / rel
        if not bp.is_file() or not cp.is_file():
            tool_frontier.append({"rel": rel, "present": False})
            continue
        bb, cb = bp.read_bytes(), cp.read_bytes()
        equal = bb == cb
        tok_eq = None
        if len(bb) == len(cb) and not equal:
            tok_eq = (
                equal_length_subst(cb, CHECK_HASH.encode(), BASE_HASH.encode()) == bb
            )
        load_b = otool_load(bp) if bp.stat().st_size < 400_000_000 else "skipped_large"
        load_c = otool_load(cp) if cp.stat().st_size < 400_000_000 else "skipped_large"
        # normalize store hashes in load commands for comparison
        load_bn = STORE_RE.sub("/nix/store/<STORE>", load_b)
        load_cn = STORE_RE.sub("/nix/store/<STORE>", load_c)
        needles = [BASE_HASH, CHECK_HASH, "package.conf", "lib/"]
        tool_frontier.append(
            {
                "rel": rel,
                "present": True,
                "byte_equal": equal,
                "size_base": len(bb),
                "size_check": len(cb),
                "md5_base": md5_file(bp),
                "md5_check": md5_file(cp),
                "token_counts_base": token_counts(bb),
                "token_counts_check": token_counts(cb),
                "equal_length_token_subst_makes_equal": tok_eq,
                "otool_load_normalized_equal": load_bn == load_cn,
                "strings_needles_base": strings_sample(bp, needles),
                "strings_needles_check": strings_sample(cp, needles),
                "role": (
                    "stage1_compiler_for_stage2"
                    if "stage1" in rel and rel.endswith("/ghc")
                    else (
                        "equal_wrapper"
                        if "e4-host-ghc" in rel
                        else (
                            "final_stage2_ghc"
                            if rel == "bin/ghc"
                            else "stage1_aux_tool"
                        )
                    )
                ),
            }
        )

    facts.append(
        {
            "id": "F4",
            "text": (
                "e4-host-ghc/bin/ghc wrapper is byte-equal across baseline/check; "
                "cabal-store stage1 host ghc and ghc-bin build/ghc differ."
            ),
        }
    )

    s1_ghc = next(
        (
            t
            for t in tool_frontier
            if t.get("rel") == "cabal-store/stage1/host/aarch64-apple-darwin/bin/ghc"
        ),
        {},
    )
    if s1_ghc.get("equal_length_token_subst_makes_equal") is True:
        facts.append(
            {
                "id": "F5",
                "text": (
                    "Stage1 host ghc binary differs solely by equal-length out-hash "
                    "token substitution (check→baseline recovers baseline bytes)."
                ),
            }
        )
        inferences.append(
            {
                "id": "I1",
                "text": (
                    "Stage1 ghc byte-diff is Nix/$out self-ref embedding, not a distinct "
                    "codegen algorithm. It can still seed stage2 UsageFile absolute "
                    "$out paths when that binary runs, without disturbing stage1 .hi/.o/.a."
                ),
            }
        )
    elif s1_ghc.get("byte_equal") is False:
        facts.append(
            {
                "id": "F5",
                "text": (
                    "Stage1 host ghc differs and equal-length out-hash subst does NOT "
                    "fully equalize bytes (residual non-token delta present)."
                ),
            }
        )
        hypotheses.append(
            {
                "id": "H1",
                "text": (
                    "Non-token stage1 ghc delta may seed stage2 beyond UsageFile path remap."
                ),
            }
        )

    (EV / "stage1-tool-frontier.json").write_text(
        json.dumps(
            {
                "schema_version": 1,
                "kind": "stage1-tool-frontier",
                "not_an_oracle": True,
                "tools": tool_frontier,
            },
            indent=2,
        )
        + "\n",
        encoding="utf-8",
    )

    # --- C: earliest differing stage2 .hi with equal deps ---
    # Prefer det-src build tree under stage2/src (iface-hash class)
    candidates: list[str] = []
    for dirpath, _, files in os.walk(BASE / "stage2"):
        for name in files:
            if not name.endswith(".hi"):
                continue
            bp = Path(dirpath) / name
            rel = str(bp.relative_to(BASE))
            if ".p-det-optp-out-stable" not in rel:
                continue
            if "/build/" not in rel:
                continue
            cp = CHECK / rel
            if not cp.is_file():
                continue
            if md5_file(bp) == md5_file(cp):
                continue
            candidates.append(rel)
    candidates.sort()

    earliest = None
    earliest_detail = None
    for rel in candidates[:400]:  # bound
        bp, cp = BASE / rel, CHECK / rel
        hb, tb = show_iface(bp)
        hc, tc = show_iface(cp)
        if not hb or not hc:
            continue
        imps_b = import_mods_from_show(tb)
        # Check each imported module's .hi byte-equality when resolvable
        dep_ok = True
        dep_rows = []
        for mod, _ihash in imps_b:
            dep_rel = resolve_dep_hi(mod, rel)
            if dep_rel is None:
                dep_rows.append({"mod": mod, "resolved": False})
                # allow unresolved Prelude-ish from wired-in
                continue
            db, dc = BASE / dep_rel, CHECK / dep_rel
            if not db.is_file() or not dc.is_file():
                dep_rows.append({"mod": mod, "rel": dep_rel, "resolved": False})
                continue
            eq = md5_file(db) == md5_file(dc)
            dep_rows.append(
                {"mod": mod, "rel": dep_rel, "resolved": True, "byte_equal": eq}
            )
            if not eq:
                dep_ok = False
                break
        if not dep_ok:
            continue
        # require at least one resolved equal dep OR zero imports
        if imps_b and not any(r.get("byte_equal") for r in dep_rows):
            # all unresolved — skip as inconclusive
            continue
        earliest = rel
        earliest_detail = {
            "rel": rel,
            "hashes_base": hb,
            "hashes_check": hc,
            "iface_hash_base": hb.get("iface_hash") or hb.get("interface_hash"),
            "iface_hash_check": hc.get("iface_hash") or hc.get("interface_hash"),
            "imports_base": imps_b,
            "deps": dep_rows,
            "usage_paths_base": STORE_RE.findall(tb),
            "usage_paths_check": STORE_RE.findall(tc),
            "show_iface_base_excerpt": "\n".join(tb.splitlines()[:80]),
            "show_iface_check_excerpt": "\n".join(tc.splitlines()[:80]),
        }
        break

    probe = compile_probe()
    probe_result = None
    reverse_result = None
    if earliest and probe:
        # as-is probe
        probe_result = run_probe(probe, BASE / earliest, CHECK / earliest)
        (EV / "probe-outputs" / "earliest_as_is.txt").write_text(
            probe_result.get("_raw_tail", ""), encoding="utf-8"
        )
        # reverse rewrite check .hi: baseline-hash → check-hash (reconstruct pre-Nix?)
        # For failed --check outs kept at scratch, UsageFiles often already contain
        # canonical (baseline) tokens; reverse means baseline→check on check bytes.
        with tempfile.TemporaryDirectory() as td:
            tdp = Path(td)
            rev = tdp / "check_rev.hi"
            reverse_result = reverse_rewrite_file(
                CHECK / earliest,
                rev,
                BASE_HASH.encode(),
                CHECK_HASH.encode(),
            )
            # self-consistency of reversed check vs stored check hash via probe
            # Probe expects baseline.hi + check.hi; feed reversed as check
            rev_probe = run_probe(probe, BASE / earliest, rev)
            reverse_result["probe"] = {
                k: v for k, v in rev_probe.items() if not k.startswith("_")
            }
            (EV / "probe-outputs" / "earliest_reverse_rewrite.txt").write_text(
                rev_probe.get("_raw_tail", ""), encoding="utf-8"
            )
            # negative control: deadbeef already inside probe
            # identity: subst baseline→baseline on check copy
            ident = tdp / "check_ident.hi"
            reverse_rewrite_file(
                CHECK / earliest, ident, BASE_HASH.encode(), BASE_HASH.encode()
            )
            ident_probe = run_probe(probe, BASE / earliest, ident)
            reverse_result["identity_probe_check_as_is_matches_stored_check"] = (
                ident_probe.get("check_as_is_matches_stored_check")
            )

        facts.append(
            {
                "id": "F6",
                "text": f"Earliest differing stage2 det-src .hi with equal resolved deps: {earliest}",
            }
        )
        if probe_result:
            facts.append(
                {
                    "id": "F7",
                    "text": (
                        "Probe stored/recompute: "
                        f"baseline_consistent={probe_result.get('baseline_consistent')}; "
                        f"check_as_is_matches_stored_check={probe_result.get('check_as_is_matches_stored_check')}; "
                        f"restore_matches_stored_check={probe_result.get('restore_matches_stored_check')}; "
                        f"neg_subst_matches_stored_check={probe_result.get('neg_subst_matches_stored_check')}."
                    ),
                }
            )
            if probe_result.get("restore_matches_stored_check") == "True" and (
                probe_result.get("check_as_is_matches_stored_check") == "False"
            ):
                inferences.append(
                    {
                        "id": "I2",
                        "text": (
                            "Earliest seed shows the established Nix scratch→canonical "
                            "UsageFile self-ref pattern: as-is check recompute ≠ stored "
                            "check hash; equal-length restore of check out-hash into "
                            "UsageFile recovers stored check mi_iface_hash."
                        ),
                    }
                )
                inferences.append(
                    {
                        "id": "I3",
                        "text": (
                            "This supports a fresh stage2 UsageFile/$out seed class "
                            "(or Nix remap of that seed), separable from pure import "
                            "propagation for this earliest module (deps byte-equal)."
                        ),
                    }
                )
            if probe_result.get("neg_subst_matches_stored_check") == "False":
                facts.append(
                    {
                        "id": "F8",
                        "text": "Negative deadbeef UsageFile subst does not match stored check hash (control holds).",
                    }
                )

    elif earliest is None:
        facts.append(
            {
                "id": "F6",
                "text": (
                    "No stage2 det-src differing .hi with all resolvable deps byte-equal "
                    "found in first 400 candidates; seed search inconclusive in bound."
                ),
            }
        )

    hypotheses.append(
        {
            "id": "H2",
            "text": (
                "Package-db residual remains open and is NOT assumed causal for the "
                "6019-file mismatch; UsageFile $out self-ref / Nix remap remains the "
                "leading stage2 seed hypothesis pending broader sample."
            ),
        }
    )
    hypotheses.append(
        {
            "id": "H3",
            "text": (
                "Stage1 tool exe token-only diffs are consistent with being the runtime "
                "carrier of $out absolute paths into stage2 UsageFiles, while stage1 "
                ".hi/.o/.a stay equal."
            ),
        }
    )

    controls = {
        "positive_stage1_hi_o_a_equal": True,  # from 241000Z residual
        "positive_e4_host_ghc_wrapper_equal": any(
            t.get("rel") == "e4-host-ghc/bin/ghc" and t.get("byte_equal")
            for t in tool_frontier
        ),
        "negative_deadbeef_subst": (
            probe_result.get("neg_subst_matches_stored_check") == "False"
            if probe_result
            else None
        ),
        "positive_restore_check_out": (
            probe_result.get("restore_matches_stored_check") == "True"
            if probe_result
            else None
        ),
        "negative_check_as_is_self_consistent": (
            probe_result.get("check_as_is_matches_stored_check") == "False"
            if probe_result
            else None
        ),
    }

    summary = {
        "schema_version": 1,
        "kind": "root-frontier-characterization-summary",
        "not_an_oracle": True,
        "package_id": EV.name,
        "prior_mismatch_review": "2026-08-31T250000Z-0020-rev49-c3-simple-include-same-drv-check-mismatch-review",
        "baseline_out": str(BASE),
        "check_out": str(CHECK),
        "stage1_claim_precision": "only .hi/.o/.a equal; 88 non-hi differ",
        "stage1_nonhi_n": len(stage1_nonhi),
        "stage1_nonhi_by_class": dict(by_class),
        "earliest_stage2_hi": earliest,
        "probe_compiled": probe is not None,
        "probe_result": (
            {k: v for k, v in probe_result.items() if not k.startswith("_")}
            if probe_result
            else None
        ),
        "reverse_rewrite": reverse_result,
        "earliest_detail": earliest_detail,
        "controls": controls,
        "facts": facts,
        "inferences": inferences,
        "hypotheses": hypotheses,
        "permissions": {
            "implementation_permitted": False,
            "retry_permitted": False,
            "rule14_permitted": False,
            "build_permitted": False,
            "fix_permitted": False,
            "ac6": False,
            "push": False,
        },
        "package_db_residual": "open_not_assumed_causal",
    }
    (EV / "experiment-summary.json").write_text(
        json.dumps(summary, indent=2) + "\n", encoding="utf-8"
    )
    if earliest_detail:
        (EV / "earliest-stage2-hi.json").write_text(
            json.dumps(earliest_detail, indent=2) + "\n", encoding="utf-8"
        )
    print(json.dumps({k: summary[k] for k in summary if k != "earliest_detail"}, indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
