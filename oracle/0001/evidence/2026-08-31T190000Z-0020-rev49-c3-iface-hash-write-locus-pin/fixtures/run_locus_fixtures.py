#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Bounded fixture-level locus probes (no nix build)."""
from __future__ import annotations

import importlib.util
import json
import os
import tempfile
from pathlib import Path

# fixtures/ → package → evidence → 0001 → oracle → repo root
ROOT = Path(__file__).resolve().parents[5]
OPTP = ROOT / "nix" / "optp_out_stable.py"
BASE_HASH = "hm27f8b1gcd3ssbbxmrxyr649ypbh4qx"
CHECK_HASH = "1zczfqngn460k3s9kbssj6308znhnlhd"
SHADOW = ".p-det-optp-out-stable"


def load_optp():
    spec = importlib.util.spec_from_file_location("optp", OPTP)
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


def parse_incs(argv):
    incs = []
    i = 0
    while i < len(argv):
        a = argv[i]
        if a == "-I" and i + 1 < len(argv):
            incs.append(argv[i + 1])
            i += 2
            continue
        if a.startswith("-I") and len(a) > 2:
            incs.append(a[2:])
        i += 1
    return incs


def parse_outdirs(argv):
    out = []
    i = 0
    while i < len(argv):
        a = argv[i]
        if a in ("-outputdir", "-odir", "-hidir") and i + 1 < len(argv):
            out.append(argv[i + 1])
            i += 2
            continue
        i += 1
    return out


def run_case(optp, name, out_hash, include_hash):
    with tempfile.TemporaryDirectory(prefix="locus-") as td:
        td = Path(td)
        cwd = td / "cwd"
        cwd.mkdir()
        out = cwd / f"{out_hash}-out"
        build = out / "stage2/build/host/aarch64-apple-darwin/array-0.5.8.0/build"
        auto = build / "autogen"
        auto.mkdir(parents=True)
        macros = auto / "cabal_macros.h"
        macros.write_text("/*m*/\n", encoding="utf-8")
        (cwd / "Dummy.hs").write_text("module Dummy where\n", encoding="utf-8")
        include_root = out if include_hash == out_hash else (td / f"{include_hash}-other")
        inc = include_root / "stage2/store/host/aarch64-apple-darwin/lib/rts-1.0.3/include"
        inc.mkdir(parents=True, exist_ok=True)
        (inc / "MachDeps.h").write_text("/*x*/\n", encoding="utf-8")
        include_path = str(inc)
        user = [
            "--make",
            "Dummy",
            "-fbuilding-cabal-package",
            "-XHaskell2010",
            "-outputdir",
            str(build),
            "-odir",
            str(build),
            "-hidir",
            str(build),
            "-I" + str(auto),
            "-I" + include_path,
            "-optP-include",
            "-optP" + str(macros),
        ]
        tr = optp.transform(user, str(out), str(cwd))
        incs = parse_incs(tr.argv)
        outdirs = parse_outdirs(tr.argv)
        sticky = include_hash == BASE_HASH and out_hash == CHECK_HASH
        same = include_hash == out_hash
        return {
            "name": name,
            "out_hash": out_hash,
            "include_hash_in_path": include_hash,
            "includes_after": incs,
            "outdirs_after": outdirs,
            "same_out_I_rewritten_to_shadow": same and any(SHADOW in x for x in incs),
            "same_out_outdir_rewritten_to_shadow": any(SHADOW in x for x in outdirs),
            "sticky_baseline_abs_I_preserved": sticky and any(BASE_HASH in x for x in incs),
            "sticky_baseline_I_not_shadowed": sticky
            and not any(SHADOW in x and "rts-1.0.3" in x for x in incs),
            "copyback_n": len(tr.copyback),
            "no_out_hash_in_shadow_incs": all(
                out_hash not in x for x in incs if SHADOW in x
            ),
        }


def copy_back_identity(optp):
    with tempfile.TemporaryDirectory(prefix="cb-") as td:
        td = Path(td)
        shadow = td / "shadow"
        real = td / "real"
        shadow.mkdir()
        payload = b"HI-PAYLOAD-" + os.urandom(8)
        (shadow / "M.hi").write_bytes(payload)
        optp.copy_back_output_artifacts([(str(shadow), str(real))])
        return {
            "copy_back_byte_identical": (real / "M.hi").read_bytes() == payload,
            "payload_sha256": __import__("hashlib").sha256(payload).hexdigest(),
        }


def static_scan():
    src = OPTP.read_text(encoding="utf-8")
    return {
        "optp_path": str(OPTP),
        "optp_contains_writeBinIface": "writeBinIface" in src,
        "optp_contains_mi_iface_hash": "mi_iface_hash" in src,
        "overwrite_copy_is_read_bytes_write_bytes": "write_bytes(src.read_bytes())"
        in src,
        "stabilize_gated_on_out_optp_files": (
            "if out_files:" in src and "stabilize_out_rooted_includes_and_outdirs" in src
        ),
        "UsageFile_mention_count": src.count("UsageFile"),
    }


def preserved_base_hi_tokens():
    base = Path("/nix/store/hm27f8b1gcd3ssbbxmrxyr649ypbh4qx-ghc-jvm-native-oracle-9.14")
    check = Path("/nix/store/1zczfqngn460k3s9kbssj6308znhnlhd-ghc-jvm-native-oracle-9.14")
    rel = (
        "stage2/src/array-0.5.8.0/.p-det-optp-out-stable/stage2/build/host/"
        "aarch64-apple-darwin/array-0.5.8.0/build/Data/Array/Base.hi"
    )
    b = (base / rel).read_bytes()
    c = (check / rel).read_bytes()
    bh = BASE_HASH.encode()
    ch = CHECK_HASH.encode()
    return {
        "rel": rel,
        "len_baseline": len(b),
        "len_check": len(c),
        "byte_equal": b == c,
        "baseline_token_in_baseline_hi": bh in b,
        "baseline_token_in_check_hi": bh in c,
        "check_token_in_baseline_hi": ch in b,
        "check_token_in_check_hi": ch in c,
        "sha256_baseline": __import__("hashlib").sha256(b).hexdigest(),
        "sha256_check": __import__("hashlib").sha256(c).hexdigest(),
    }


def main():
    optp = load_optp()
    out = {
        "schema_version": 1,
        "kind": "write-locus-pin-fixtures",
        "not_an_oracle": True,
        "stabilize_cases": [
            run_case(optp, "same_out_check_with_optP", CHECK_HASH, CHECK_HASH),
            run_case(
                optp, "sticky_baseline_I_with_check_out_optP", CHECK_HASH, BASE_HASH
            ),
            run_case(optp, "same_out_baseline_with_optP", BASE_HASH, BASE_HASH),
        ],
        "copy_back": copy_back_identity(optp),
        "static_scan": static_scan(),
        "preserved_Base_hi": preserved_base_hi_tokens(),
    }
    print(json.dumps(out, indent=2))
    return out


if __name__ == "__main__":
    main()
