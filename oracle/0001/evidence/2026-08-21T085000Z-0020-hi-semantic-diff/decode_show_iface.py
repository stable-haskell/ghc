#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Field-by-field --show-iface decoder for E5 .hi pairs.

Presentation noise skipped: TraceBinIFace Magic/Version/Way header.
Does not execute the check compiler.
Fingerprint Binary = two Word64 via putULEB128 (GHC.Utils.Binary).
"""
from __future__ import annotations

import hashlib
import json
import re
from collections import OrderedDict
from pathlib import Path

EV = Path(__file__).resolve().parent
ORIG = Path("/nix/store/llniv2pmphq6f86wqhg8iw8z48wl791x-ghc-jvm-native-oracle-9.14")
COPY = Path(".cache/forensics/9zx9g6p3wiz6bbnvzmcbwk20l3idpnf6-ghc-jvm-native-oracle-9.14").resolve()
if not COPY.is_dir():
    COPY = Path(
        "/Users/angerman/Projects/zw3rk/jvm-ghc/.cache/forensics/"
        "9zx9g6p3wiz6bbnvzmcbwk20l3idpnf6-ghc-jvm-native-oracle-9.14"
    )

PAIRS = [
    {
        "id": "ghc-bignum-Dummy",
        "kind": "dummy",
        "rel": "cabal-store/stage2/host/aarch64-apple-darwin/lib/ghc-bignum-1.4/Dummy.hi",
        "dump": "cabal-store_stage2_host_aarch64-apple-darwin_lib_ghc-bignum-1.4_Dummy.hi.txt",
    },
    {
        "id": "ghc-prim-Dummy",
        "kind": "dummy",
        "rel": "cabal-store/stage2/host/aarch64-apple-darwin/lib/ghc-prim-0.13.1/Dummy.hi",
        "dump": "cabal-store_stage2_host_aarch64-apple-darwin_lib_ghc-prim-0.13.1_Dummy.hi.txt",
    },
    {
        "id": "Data.Maybe",
        "kind": "ordinary",
        "rel": "cabal-store/stage2/host/aarch64-apple-darwin/lib/base-4.22.0.0/Data/Maybe.hi",
        "dump": "cabal-store_stage2_host_aarch64-apple-darwin_lib_base-4.22.0.0_Data_Maybe.hi.txt",
        "usage_target_id": "GHC.Internal.Data.Maybe",
    },
    {
        "id": "GHC.Internal.Data.Maybe",
        "kind": "usage-target-of-Data.Maybe",
        "rel": (
            "cabal-store/stage2/host/aarch64-apple-darwin/lib/"
            "ghc-internal-9.1400.0/GHC/Internal/Data/Maybe.hi"
        ),
        "dump": (
            "cabal-store_stage2_host_aarch64-apple-darwin_lib_"
            "ghc-internal-9.1400.0_GHC_Internal_Data_Maybe.hi.txt"
        ),
    },
    {
        "id": "Distribution.Backpack.Id",
        "kind": "ordinary-with-home-usages",
        "rel": (
            "cabal-store/stage2/host/aarch64-apple-darwin/lib/"
            "Cabal-3.17.0.1/Distribution/Backpack/Id.hi"
        ),
        "dump": (
            "cabal-store_stage2_host_aarch64-apple-darwin_lib_"
            "Cabal-3.17.0.1_Distribution_Backpack_Id.hi.txt"
        ),
        "usage_target_id": "Distribution.Simple.Compiler",
    },
    {
        "id": "Distribution.Simple.Compiler",
        "kind": "usage-target-of-Id",
        "rel": (
            "cabal-store/stage2/host/aarch64-apple-darwin/lib/"
            "Cabal-3.17.0.1/Distribution/Simple/Compiler.hi"
        ),
        "dump": (
            "cabal-store_stage2_host_aarch64-apple-darwin_lib_"
            "Cabal-3.17.0.1_Distribution_Simple_Compiler.hi.txt"
        ),
    },
]

# pprModIface field order (causal flags live inside Self-Recomp, printed
# after interface hash). Load.hs pprModIface.
PPR_ORDER = [
    "interface_header",
    "ABI hash",
    "interface hash",
    "export avails hash",
    "orphan-like hash",
    "src hash",
    "flags fingerprint",
    "flags_detail",
    "opt hash",
    "hpc hash",
    "plugin hash",
    "usages",
    "orphan hash",
    "sig of",
    "exports_block",
    "defaults_block",
    "direct package dependencies",
    "decl_fingerprints",
]

HASH_LINE = re.compile(
    r"^\s*(ABI hash|interface hash|export avails hash|orphan-like hash|"
    r"src hash|opt hash|hpc hash|plugin hash|orphan hash):\s*([0-9a-f]{32})\s*$"
)
FLAGS_FP = re.compile(r"flags:\s*fingerprint:\s*([0-9a-f]{32})")
HEX32 = re.compile(r"^[0-9a-f]{32}$")


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as fh:
        for chunk in iter(lambda: fh.read(1 << 16), b""):
            h.update(chunk)
    return h.hexdigest()


def sha256_text(text: str) -> str:
    return hashlib.sha256(text.encode("utf-8")).hexdigest()


def uleb_len(n: int) -> int:
    if n == 0:
        return 1
    c = 0
    while n:
        n >>= 7
        c += 1
    return c


def fp_uleb(hx: str) -> dict:
    w1 = int(hx[:16], 16)
    w2 = int(hx[16:], 16)
    return {
        "hex": hx,
        "w1_hex": hx[:16],
        "w2_hex": hx[16:],
        "uleb_w1": uleb_len(w1),
        "uleb_w2": uleb_len(w2),
        "uleb_total": uleb_len(w1) + uleb_len(w2),
    }


def first_diff_offset(a: bytes, b: bytes) -> int | None:
    for i, (x, y) in enumerate(zip(a, b)):
        if x != y:
            return i
    if len(a) != len(b):
        return min(len(a), len(b))
    return None


def classify_binary_first_diff(offset: int | None, size_delta: int) -> str:
    if offset is None:
        return "none"
    # Dummy/Maybe: magic+version+way occupy bytes 0-9; RelBin forward
    # pointers follow. Size-changing payloads move those pointers.
    if size_delta != 0 and offset == 13:
        return (
            "relbin_forward_pointer_table "
            "(layout; pointer values track payload size, not a semantic field)"
        )
    if size_delta == 0:
        return (
            "payload_fingerprint_uleb "
            "(same-size pair; RelBin pointers did not shift)"
        )
    return f"payload_or_relbin offset={offset} size_delta={size_delta}"


def parse_show_iface(text: str) -> OrderedDict:
    d: OrderedDict = OrderedDict()
    body: list[str] = []
    skip = True
    for line in text.splitlines():
        if line.startswith("interface "):
            skip = False
        if skip:
            continue
        body.append(line)
    d["interface_header"] = body[0] if body else ""
    usages_lines: list[str] = []
    in_usages = False
    for line in body:
        if in_usages:
            if re.match(r"^\s+orphan hash:", line):
                in_usages = False
            else:
                usages_lines.append(line)
                continue
        m = HASH_LINE.match(line)
        if m:
            d[m.group(1)] = m.group(2)
        m = FLAGS_FP.search(line)
        if m:
            d["flags fingerprint"] = m.group(1)
        if "no detailed info" in line:
            d["flags_detail"] = "missing (Opt_WriteSelfRecompFlags off)"
        if line.strip().startswith("usages:"):
            in_usages = True
            usages_lines = [line]
        if line.strip().startswith("direct package dependencies:"):
            d["direct package dependencies"] = line.strip()
        if line.strip().startswith("sig of:"):
            d["sig of"] = line.strip()
    d["usages"] = "\n".join(usages_lines)
    t = "\n".join(body)

    def block(start: str, end: str) -> str:
        m = re.search(
            re.escape(start) + r"\n(.*?)(?=\n" + re.escape(end) + r"\n)", t, re.S
        )
        return m.group(1).strip() if m else ""

    d["exports_block"] = block("exports:", "defaults:")
    d["defaults_block"] = block("defaults:", "direct module dependencies:")
    decls = [
        line.strip()
        for line in body
        if HEX32.match(line.strip())
    ]
    d["decl_fingerprints"] = decls
    d["body_sha256"] = sha256_text("\n".join(body) + "\n")
    return d


def decode_pair(spec: dict) -> dict:
    orig_hi = ORIG / spec["rel"]
    copy_hi = COPY / spec["rel"]
    orig_txt = (EV / "raw/orig" / spec["dump"]).read_text(encoding="utf-8")
    copy_txt = (EV / "raw/copy" / spec["dump"]).read_text(encoding="utf-8")
    po = parse_show_iface(orig_txt)
    pc = parse_show_iface(copy_txt)
    ob = orig_hi.read_bytes()
    cb = copy_hi.read_bytes()
    fields = []
    ppr_first_diff = None
    causal_first_diff = None
    for k in PPR_ORDER:
        a, b = po.get(k), pc.get(k)
        eq = a == b
        rec: dict = {"field": k, "equal": eq, "orig": a, "copy": b}
        if (
            k in ("flags fingerprint", "interface hash")
            and isinstance(a, str)
            and isinstance(b, str)
            and len(a) == 32
        ):
            rec["orig_uleb"] = fp_uleb(a)
            rec["copy_uleb"] = fp_uleb(b)
            rec["uleb_total_delta"] = (
                rec["copy_uleb"]["uleb_total"] - rec["orig_uleb"]["uleb_total"]
            )
        if not eq and ppr_first_diff is None:
            ppr_first_diff = k
        if k == "flags fingerprint" and not eq:
            causal_first_diff = "flags fingerprint (mi_sr_flag_hash / IfaceDynFlags)"
        fields.append(rec)
    flags_uleb_delta = 0
    iface_uleb_delta = 0
    for rec in fields:
        if rec["field"] == "flags fingerprint" and "uleb_total_delta" in rec:
            flags_uleb_delta = rec["uleb_total_delta"]
        if rec["field"] == "interface hash" and "uleb_total_delta" in rec:
            iface_uleb_delta = rec["uleb_total_delta"]
    size_delta = len(cb) - len(ob)
    bin_off = first_diff_offset(ob, cb)
    return {
        "id": spec["id"],
        "kind": spec["kind"],
        "rel": spec["rel"],
        "orig_hi_sha256": sha256_file(orig_hi),
        "copy_hi_sha256": sha256_file(copy_hi),
        "orig_dump_sha256": sha256_file(EV / "raw/orig" / spec["dump"]),
        "copy_dump_sha256": sha256_file(EV / "raw/copy" / spec["dump"]),
        "orig_bytes": len(ob),
        "copy_bytes": len(cb),
        "size_delta": size_delta,
        "binary_first_diff_offset": bin_off,
        "binary_first_diff_kind": classify_binary_first_diff(bin_off, size_delta),
        "ppr_first_diff_field": ppr_first_diff,
        "causal_first_diff_field": causal_first_diff or ppr_first_diff,
        "flags_uleb_delta": flags_uleb_delta,
        "iface_hash_uleb_delta": iface_uleb_delta,
        "uleb_delta_sum": flags_uleb_delta + iface_uleb_delta,
        "uleb_sum_explains_size_delta": flags_uleb_delta + iface_uleb_delta == size_delta,
        "abi_equal": po.get("ABI hash") == pc.get("ABI hash"),
        "src_equal": po.get("src hash") == pc.get("src hash"),
        "usages_equal": po.get("usages") == pc.get("usages"),
        "decls_equal": po.get("decl_fingerprints") == pc.get("decl_fingerprints"),
        "exports_equal": po.get("exports_block") == pc.get("exports_block"),
        "opt_hpc_plugin_equal": (
            po.get("opt hash") == pc.get("opt hash")
            and po.get("hpc hash") == pc.get("hpc hash")
            and po.get("plugin hash") == pc.get("plugin hash")
        ),
        "orig_abi": po.get("ABI hash"),
        "copy_abi": pc.get("ABI hash"),
        "orig_iface": po.get("interface hash"),
        "copy_iface": pc.get("interface hash"),
        "orig_flags": po.get("flags fingerprint"),
        "copy_flags": pc.get("flags fingerprint"),
        "orig_src": po.get("src hash"),
        "copy_src": pc.get("src hash"),
        "fields": fields,
        "decoder_limitation": (
            "IfaceDynFlags value not stored (FingerprintWithValue _ Nothing). "
            "flags fingerprint cannot be expanded from this .hi; see "
            "GHC.Iface.Recomp.Flags.fingerprintDynFlags."
        ),
    }


def usage_recurse(pairs: list[dict]) -> list[dict]:
    by_id = {p["id"]: p for p in pairs}
    out = []
    mapping = [
        (
            "Data.Maybe",
            "GHC.Internal.Data.Maybe",
            "60eb1fdc6b978240c8891f77ed3595b8",
            "package UsagePackageModule usg_mod_hash = mi_mod_hash (ABI)",
        ),
        (
            "Distribution.Backpack.Id",
            "Distribution.Simple.Compiler",
            "36b3cbfac4c7a90a5c232f4b3eaeeabf",
            "home UsageHomeModule usg_mod_hash = mi_mod_hash (ABI)",
        ),
    ]
    for importer_id, target_id, expected_abi, note in mapping:
        importer = by_id[importer_id]
        target = by_id[target_id]
        importer_usages = next(
            f["orig"] for f in importer["fields"] if f["field"] == "usages"
        )
        rec = {
            "importer": importer_id,
            "target": target_id,
            "note": note,
            "expected_usage_mod_hash": expected_abi,
            "target_abi_orig": target["orig_abi"],
            "target_abi_copy": target["copy_abi"],
            "target_abi_equal": target["abi_equal"],
            "target_flags_equal": target["orig_flags"] == target["copy_flags"],
            "target_iface_equal": target["orig_iface"] == target["copy_iface"],
            "usage_hash_equals_target_abi": (
                expected_abi == target["orig_abi"] == target["copy_abi"]
            ),
            "importer_usages_contain_abi": expected_abi in importer_usages,
            "importer_usages_equal": importer["usages_equal"],
        }
        out.append(rec)
    return out


def main() -> None:
    pairs = [decode_pair(spec) for spec in PAIRS]
    shared = all(
        str(p["causal_first_diff_field"]).startswith("flags fingerprint")
        and p["abi_equal"]
        and p["src_equal"]
        and p["usages_equal"]
        and p["decls_equal"]
        for p in pairs
    )
    out = {
        "schema_version": 1,
        "kind": "host-measurement",
        "not_an_oracle": True,
        "iface_reader": str(ORIG / "bin/ghc"),
        "check_ghc_executed": False,
        "presentation_noise_skipped": [
            "TraceBinIFace Magic/Version/Way wanted/got header"
        ],
        "ppr_order_note": (
            "pprModIface prints interface hash before Self-Recomp flags. "
            "Pretty-print first DIFF is therefore interface hash; causal first "
            "field is flags fingerprint."
        ),
        "binary_offset_note": (
            "Size-changing pairs first differ at RelBin forward pointers "
            "(Dummy/Maybe offset 13). That is layout, not a semantic field. "
            "Same-size Id first differs later in payload fingerprint ULEB."
        ),
        "interface_hash_inputs": (
            "computeFingerprint (mi_abi_mod_hash, mi_self_recomp_info, mi_deps). "
            "When ABI, deps, usages, src, opt/hpc/plugin match, iface hash "
            "follows flags fingerprint."
        ),
        "flags_fingerprint_inputs": (
            "fingerprintDynFlags / IfaceDynFlags: includePaths (flatten minus "
            "quote-implicit), picPOpts, opt_P_signature (wayOptP + "
            "toolSettings_opt_P_fingerprint), hcSuf, codeGenFlags, debugLevel, ..."
        ),
        "usage_hash_inputs": (
            "UsagePackageModule/UsageHomeModule usg_mod_hash is mi_mod_hash "
            "(ABI), not mi_iface_hash and not mi_sr_flag_hash."
        ),
        "shared_root_all_pairs": shared,
        "usage_recurse": usage_recurse(pairs),
        "pairs": pairs,
    }
    (EV / "decoded/semantic-diff.json").write_text(
        json.dumps(out, indent=2) + "\n", encoding="utf-8"
    )
    print(
        json.dumps(
            {
                "shared_root": shared,
                "ids": [p["id"] for p in pairs],
                "causal": [p["causal_first_diff_field"] for p in pairs],
                "ppr_first": [p["ppr_first_diff_field"] for p in pairs],
                "size": [
                    (
                        p["id"],
                        p["size_delta"],
                        p["uleb_sum_explains_size_delta"],
                        p["binary_first_diff_kind"][:40],
                    )
                    for p in pairs
                ],
                "usage_recurse": out["usage_recurse"],
            },
            indent=2,
        )
    )


if __name__ == "__main__":
    main()
