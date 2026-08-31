#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Offline equal-length-root controls for UsageFile path recording (037000Z).

No Nix build. Uses installed baseline GHC only.

Roots live under ``/tmp`` (not ``$TMPDIR``/``/var/folders``): GHC omits
UsageFile entries for includes resolved under the process temp dir even when
CPP succeeds; ``/tmp`` and ``/nix/store`` paths are recorded.

Isolates a unique probe header (locus_probe.h) so forced absolute
``-include $out/.../ghcversion.h`` does not confound copy/symlink/-I arms.
A confound arm documents that forced -include.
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
BASE = Path("/nix/store/6zcyg977wp2g2rqlvni597wsssl3s0i9-ghc-jvm-native-oracle-9.14")
GHC = str(BASE / "bin/ghc")
RTS_INC = BASE / "stage2/store/host/aarch64-apple-darwin/lib/rts-1.0.3/include"
PROBE_HEADER = "locus_probe.h"
PROBE_BODY = "#define LOCUS_PROBE_VAL 42\n"
ADD_RE = re.compile(r'addDependentFile\s+"([^"]+)"')
HASH_RE = re.compile(
    r"^\s*(iface hash|interface hash|ABI hash|src hash):\s*([0-9a-f]+)",
    re.M,
)

MOD_HS = """{-# LANGUAGE CPP #-}
module M where
#include \"locus_probe.h\"
x :: Int
x = LOCUS_PROBE_VAL
"""


def md5_bytes(b: bytes) -> str:
    return hashlib.md5(b).hexdigest()


def show_usage(hi: Path) -> dict:
    r = subprocess.run(
        [GHC, "--show-iface", str(hi)], capture_output=True, text=True, timeout=90
    )
    text = (r.stdout or "") + (r.stderr or "")
    paths = ADD_RE.findall(text)
    hashes = {m.group(1): m.group(2) for m in HASH_RE.finditer(text)}
    return {
        "paths": paths,
        "iface_hash": hashes.get("iface hash") or hashes.get("interface hash"),
        "abi_hash": hashes.get("ABI hash"),
        "src_hash": hashes.get("src hash"),
        "n_abs": sum(1 for p in paths if p.startswith("/")),
        "n_rel": sum(1 for p in paths if not p.startswith("/")),
        "abs_paths": [p for p in paths if p.startswith("/")],
        "rel_paths": [p for p in paths if not p.startswith("/")],
        "probe_paths": [p for p in paths if PROBE_HEADER in p],
        "ghcversion_paths": [p for p in paths if "ghcversion.h" in p],
    }


def compile_one(
    workdir: Path,
    include_flag: str,
    exec_cwd: Path | None = None,
    *,
    extra_args: list[str] | None = None,
) -> dict:
    workdir.mkdir(parents=True, exist_ok=True)
    src = workdir / "M.hs"
    src.write_text(MOD_HS)
    cwd = exec_cwd or workdir
    if exec_cwd is not None and not (exec_cwd / "M.hs").exists():
        (exec_cwd / "M.hs").write_text(MOD_HS)
    cmd = [
        GHC,
        "-c",
        "-O0",
        "-fforce-recomp",
        include_flag,
        "-fwrite-if-self-recomp",
        *(extra_args or []),
        "M.hs" if exec_cwd is not None else str(src.name),
    ]
    r = subprocess.run(cmd, cwd=str(cwd), capture_output=True, text=True, timeout=120)
    hi = cwd / "M.hi"
    out = {
        "cmd": cmd,
        "cwd": str(cwd),
        "include_flag": include_flag,
        "exit": r.returncode,
        "stderr_tail": (r.stderr or "")[-500:],
        "hi_exists": hi.is_file(),
    }
    if hi.is_file():
        out["usage"] = show_usage(hi)
        out["hi_md5"] = md5_bytes(hi.read_bytes())
    return out


def pad_root(base: Path, label: str, width: int = 48) -> Path:
    name = f"ghcjvm037_{label}_"
    pad = max(0, width - len(name))
    d = base / (name + ("p" * pad))
    if d.exists():
        shutil.rmtree(d)
    d.mkdir(parents=True)
    return d


def place_probe(dest: Path) -> None:
    dest.parent.mkdir(parents=True, exist_ok=True)
    dest.write_text(PROBE_BODY)


def main() -> int:
    assert RTS_INC.is_dir(), RTS_INC
    stamp = time.strftime("%Y%m%dT%H%M%S")
    td = Path(f"/tmp/ghcjvm037_uf_{stamp}")
    if td.exists():
        shutil.rmtree(td)
    td.mkdir(parents=True)

    results = {
        "schema_version": 1,
        "kind": "usagefile-remap-locus-offline-controls",
        "not_an_oracle": True,
        "probe_header": PROBE_HEADER,
        "rts_inc": str(RTS_INC),
        "baseline_out": str(BASE),
        "workdir": str(td),
        "arms": {},
        "controls": {},
        "notes": [
            "Roots under /tmp not $TMPDIR: GHC omits UsageFile for includes under "
            "the process temp directory even when CPP succeeds.",
            "Probe header is unique (locus_probe.h) so forced -include ghcversion.h "
            "does not dominate copy/symlink/relative arms.",
            "Symlink-via-relative -I records the relative symlink path string "
            "(does not resolve to absolute target in UsageFile).",
        ],
    }

    try:
        root_a = pad_root(td, "A")
        root_b = pad_root(td, "B")
        assert len(str(root_a)) == len(str(root_b)), (
            len(str(root_a)),
            len(str(root_b)),
            root_a,
            root_b,
        )
        results["equal_length_roots"] = {
            "root_a": str(root_a),
            "root_b": str(root_b),
            "len": len(str(root_a)),
        }

        abs_probe_a = root_a / "fakeout" / "lib" / "rts-1.0.3" / "include" / PROBE_HEADER
        abs_probe_b = root_b / "fakeout" / "lib" / "rts-1.0.3" / "include" / PROBE_HEADER
        place_probe(abs_probe_a)
        place_probe(abs_probe_b)

        # Arm 1: absolute -I into equal-length root (positive abs UsageFile)
        results["arms"]["absolute_equal_length_root_absroot_a"] = compile_one(
            root_a / "build_abs_a",
            "-I" + str(abs_probe_a.parent),
            exec_cwd=root_a / "build_abs_a",
        )
        results["arms"]["absolute_equal_length_root_absroot_b"] = compile_one(
            root_b / "build_abs_b",
            "-I" + str(abs_probe_b.parent),
            exec_cwd=root_b / "build_abs_b",
        )

        # Arm 2: relative SHADOW copy
        for root, tag in ((root_a, "copy_a"), (root_b, "copy_b")):
            shadow = root / "mod" / ".p-det-optp-out-stable" / "inc"
            place_probe(shadow / PROBE_HEADER)
            work = root / "mod"
            results["arms"][f"rel_shadow_copy_{tag}"] = compile_one(
                work, "-I.p-det-optp-out-stable/inc", exec_cwd=work
            )

        # Arm 3: relative SHADOW symlink → absolute equal-length probe
        for root, tag, target in (
            (root_a, "link_a", abs_probe_a),
            (root_b, "link_b", abs_probe_b),
        ):
            shadow = root / "mod_link" / ".p-det-optp-out-stable" / "inc"
            shadow.mkdir(parents=True, exist_ok=True)
            link = shadow / PROBE_HEADER
            if link.exists() or link.is_symlink():
                link.unlink()
            os.symlink(str(target), link)
            work = root / "mod_link"
            results["arms"][f"rel_shadow_symlink_{tag}"] = compile_one(
                work, "-I.p-det-optp-out-stable/inc", exec_cwd=work
            )

        # Arm 4: plain relative -I copy
        for root, tag in ((root_a, "plain_a"), (root_b, "plain_b")):
            place_probe(root / "mod_plain" / "inc" / PROBE_HEADER)
            work = root / "mod_plain"
            results["arms"][f"rel_plain_copy_{tag}"] = compile_one(
                work, "-Iinc", exec_cwd=work
            )

        # Arm 5: module-cwd shadow
        for root, tag in ((root_a, "cwd_a"), (root_b, "cwd_b")):
            work = root / "mod_cwd"
            place_probe(work / ".p-det-optp-out-stable" / PROBE_HEADER)
            results["arms"][f"module_cwd_shadow_{tag}"] = compile_one(
                work, "-I.p-det-optp-out-stable", exec_cwd=work
            )

        # Arm 6: relative -optP -I (parity with driver optP channel)
        for root, tag in ((root_a, "optp_a"), (root_b, "optp_b")):
            place_probe(root / "mod_optp" / ".p-det-optp-out-stable" / "inc" / PROBE_HEADER)
            work = root / "mod_optp"
            results["arms"][f"rel_optP_I_{tag}"] = compile_one(
                work,
                "-optP-I.p-det-optp-out-stable/inc",
                exec_cwd=work,
                extra_args=["-I.p-det-optp-out-stable/inc"],
            )

        # Arm 7: confound — forced absolute -include ghcversion
        shadow = root_a / "mod_confound" / ".p-det-optp-out-stable" / "inc"
        place_probe(shadow / PROBE_HEADER)
        work = root_a / "mod_confound"
        results["arms"]["confound_forced_ghcversion_include"] = compile_one(
            work, "-I.p-det-optp-out-stable/inc", exec_cwd=work
        )
        v = subprocess.run(
            [
                GHC,
                "-c",
                "-O0",
                "-fforce-recomp",
                "-I.p-det-optp-out-stable/inc",
                "-fwrite-if-self-recomp",
                "M.hs",
                "-v",
            ],
            cwd=str(work),
            capture_output=True,
            text=True,
            timeout=120,
        )
        clang_lines = [
            ln
            for ln in ((v.stderr or "") + (v.stdout or "")).splitlines()
            if "clang -E" in ln and "ghcversion.h" in ln
        ]
        results["confound_cpp_argv"] = {
            "n_clang_E_lines_with_ghcversion": len(clang_lines),
            "sample_clang_E_line": clang_lines[0] if clang_lines else None,
            "has_absolute_include_ghcversion": any(
                "-include /nix/store/" in ln and "ghcversion.h" in ln
                for ln in clang_lines
            ),
            "has_absolute_I_rts_1_0_3_include": any(
                "rts-1.0.3/include" in ln for ln in clang_lines
            ),
            "has_absolute_I_rts_headers_include": any(
                "rts-headers-1.0.3/include" in ln for ln in clang_lines
            ),
        }
    finally:
        # Keep workdir for inspection; record path. Cleanup optional.
        results["workdir_preserved"] = str(td)

    def usage(arm: str) -> dict:
        return (results["arms"].get(arm) or {}).get("usage") or {}

    abs_a = usage("absolute_equal_length_root_absroot_a")
    abs_b = usage("absolute_equal_length_root_absroot_b")
    copy_a = usage("rel_shadow_copy_copy_a")
    copy_b = usage("rel_shadow_copy_copy_b")
    link_a = usage("rel_shadow_symlink_link_a")
    plain_a = usage("rel_plain_copy_plain_a")
    cwd_a = usage("module_cwd_shadow_cwd_a")
    optp_a = usage("rel_optP_I_optp_a")
    confound = usage("confound_forced_ghcversion_include")

    def probe_rel_only(u: dict) -> bool:
        pp = u.get("probe_paths") or []
        return bool(pp) and all(not p.startswith("/") for p in pp)

    def probe_abs_any(u: dict) -> bool:
        return any(p.startswith("/") for p in (u.get("probe_paths") or []))

    results["controls"] = {
        "positive_absolute_equal_length_records_abs_probe_usage": probe_abs_any(abs_a),
        "positive_rel_shadow_copy_records_rel_probe_usage": probe_rel_only(copy_a),
        "positive_rel_plain_copy_records_rel_probe_usage": probe_rel_only(plain_a),
        "positive_module_cwd_shadow_records_rel_probe_usage": probe_rel_only(cwd_a),
        "positive_rel_optP_I_records_rel_probe_usage": probe_rel_only(optp_a),
        # Symlink via relative -I keeps relative UsageFile of the link path
        # (does NOT resolve to absolute target) — positive stability property.
        "positive_rel_shadow_symlink_records_rel_link_path_not_abs_target": probe_rel_only(
            link_a
        ),
        "self_consistent_rel_shadow_copy_iface_equal_across_equal_length_roots": (
            bool(copy_a.get("iface_hash"))
            and copy_a.get("iface_hash") == copy_b.get("iface_hash")
        ),
        "self_consistent_abs_equal_length_roots_iface_differ_when_probe_abs": (
            bool(abs_a.get("iface_hash"))
            and abs_a.get("iface_hash") != abs_b.get("iface_hash")
            and probe_abs_any(abs_a)
            and probe_abs_any(abs_b)
        ),
        "hi_md5_rel_shadow_copy_equal_across_roots": (
            (results["arms"].get("rel_shadow_copy_copy_a") or {}).get("hi_md5")
            == (results["arms"].get("rel_shadow_copy_copy_b") or {}).get("hi_md5")
        ),
        "confound_forced_ghcversion_still_abs_even_with_rel_I": bool(
            confound.get("ghcversion_paths")
        )
        and all(p.startswith("/") for p in (confound.get("ghcversion_paths") or [])),
        # Negative: absolute package-style -I embeds root token in UsageFile
        "negative_abs_I_embeds_root_token_in_probe_usage": probe_abs_any(abs_a)
        and any(str(root_a) in p for p in (abs_a.get("probe_paths") or [])),
    }

    results["observations"] = {
        "abs_equal_length_a_probe_paths": abs_a.get("probe_paths"),
        "abs_equal_length_b_probe_paths": abs_b.get("probe_paths"),
        "rel_shadow_copy_probe_paths": copy_a.get("probe_paths"),
        "rel_shadow_symlink_probe_paths": link_a.get("probe_paths"),
        "rel_plain_copy_probe_paths": plain_a.get("probe_paths"),
        "module_cwd_shadow_probe_paths": cwd_a.get("probe_paths"),
        "rel_optP_I_probe_paths": optp_a.get("probe_paths"),
        "confound_all_usage_paths": confound.get("paths"),
        "confound_ghcversion_paths": confound.get("ghcversion_paths"),
        "confound_probe_paths": confound.get("probe_paths"),
    }

    all_ok = all(bool(v) for v in results["controls"].values())
    results["all_controls_true"] = all_ok

    out_path = EV / "controls" / "offline-control-results.json"
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text(json.dumps(results, indent=2) + "\n", encoding="utf-8")
    print(
        json.dumps(
            {
                "all_controls_true": all_ok,
                "controls": results["controls"],
                "observations": results["observations"],
                "confound_cpp_argv": {
                    k: results.get("confound_cpp_argv", {}).get(k)
                    for k in (
                        "n_clang_E_lines_with_ghcversion",
                        "has_absolute_include_ghcversion",
                        "has_absolute_I_rts_1_0_3_include",
                        "has_absolute_I_rts_headers_include",
                    )
                },
            },
            indent=2,
        )
    )
    return 0 if all_ok else 1


if __name__ == "__main__":
    raise SystemExit(main())
