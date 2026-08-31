#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""One-module CPP pre-hash lever fixture (no Nix/full build; no production edits)."""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import shutil
import subprocess
import tempfile
from pathlib import Path

BASE_GHC = Path("/nix/store/hm27f8b1gcd3ssbbxmrxyr649ypbh4qx-ghc-jvm-native-oracle-9.14")
GHC = BASE_GHC / "bin" / "ghc"
PROBE = Path("/tmp/ProbeWriteSiteUsageOutRestore")
EV = Path(__file__).resolve().parents[1]
REPO = Path("/Users/angerman/Projects/zw3rk/jvm-ghc")

TOK_A = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"
TOK_B = "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"
NEG = "deadbeefdeadbeefdeadbeefdeadbeef"
assert len(TOK_A) == len(TOK_B) == len(NEG) == 32


def load_optp():
    spec = importlib.util.spec_from_file_location("optp", REPO / "nix" / "optp_out_stable.py")
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


def parse_probe(stdout: str) -> dict:
    d = {}
    for line in stdout.splitlines():
        if "=" in line and not line.startswith("usage_files"):
            k, v = line.split("=", 1)
            d[k] = v
    return d


def run_probe(hi_a: Path, hi_b: Path) -> dict:
    r = subprocess.run(
        [str(PROBE), str(hi_a), str(hi_b), TOK_A, TOK_B],
        capture_output=True,
        text=True,
    )
    kv = parse_probe(r.stdout)
    kv["_exit"] = r.returncode
    return kv


def show_iface_usage(hi: Path) -> str:
    r = subprocess.run([str(GHC), "--show-iface", str(hi)], capture_output=True, text=True)
    lines = []
    for line in r.stdout.splitlines():
        if (
            "interface hash" in line
            or "hdr.h" in line
            or TOK_A in line
            or TOK_B in line
            or "addDependentFile" in line
            or ".p-det-optp-out-stable" in line
        ):
            lines.append(line)
    return "\n".join(lines)


def compile_cpp(
    *,
    src: Path,
    include_argv: list[str],
    hidir: Path,
    cwd: Path,
    extra: list[str] | None = None,
    use_cpp: bool = True,
) -> Path:
    hidir.mkdir(parents=True, exist_ok=True)
    cmd = [str(GHC), "-O0", "-c", str(src)]
    if use_cpp:
        cmd.append("-cpp")
    cmd += list(include_argv)
    cmd += ["-hidir", str(hidir), "-odir", str(hidir)]
    if extra:
        cmd += list(extra)
    r = subprocess.run(cmd, cwd=str(cwd), capture_output=True, text=True)
    # module name from src stem
    hi = hidir / (src.stem + ".hi")
    if r.returncode != 0 or not hi.is_file():
        raise RuntimeError(
            f"rc={r.returncode} cmd={cmd} cwd={cwd}\nstderr={r.stderr[-2000:]}"
        )
    return hi


def setup_tree(base: Path, tok: str) -> dict:
    out = base / f"{tok}-out"
    inc = out / "include"
    srcdir = out / "src"
    build = out / "build"
    inc.mkdir(parents=True)
    srcdir.mkdir(parents=True)
    build.mkdir(parents=True)
    (inc / "hdr.h").write_text("/* tracked header */\n#define FIXTURE_MARK 1\n", encoding="utf-8")
    src = srcdir / "M.hs"
    src.write_text(
        "{-# LANGUAGE CPP #-}\nmodule M where\n#include \"hdr.h\"\nx :: Int\nx = FIXTURE_MARK\n",
        encoding="utf-8",
    )
    return {"out": out, "inc": inc, "src": src, "build": build, "tok": tok}


def byte_subst(data: bytes, old: str, new: str) -> bytes:
    return data.replace(old.encode(), new.encode())


def truthy(v) -> bool:
    return v in (True, "True")


def main() -> None:
    optp = load_optp()
    results: dict = {
        "schema_version": 1,
        "kind": "prehash-lever-cpp-fixture",
        "not_an_oracle": True,
        "tok_a": TOK_A,
        "tok_b": TOK_B,
        "cases": {},
        "controls": {},
    }

    with tempfile.TemporaryDirectory(prefix="prehash-lever-", dir="/tmp") as td0:
        td = Path(td0)
        tree_a = setup_tree(td, TOK_A)
        tree_b = setup_tree(td, TOK_B)

        # 1) raw absolute -I
        raw_dir = EV / "fixtures" / "artifacts" / "raw"
        raw_dir.mkdir(parents=True, exist_ok=True)
        # Relative src path; absolute -I embeds synthetic root token in UsageFile.
        hi_a_raw = compile_cpp(
            src=Path("src/M.hs"),
            include_argv=["-I" + str(tree_a["inc"])],
            hidir=tree_a["build"] / "raw",
            cwd=tree_a["out"],
        )
        hi_b_raw = compile_cpp(
            src=Path("src/M.hs"),
            include_argv=["-I" + str(tree_b["inc"])],
            hidir=tree_b["build"] / "raw",
            cwd=tree_b["out"],
        )
        (raw_dir / "A.hi").write_bytes(hi_a_raw.read_bytes())
        (raw_dir / "B.hi").write_bytes(hi_b_raw.read_bytes())
        hi_a_raw_p, hi_b_raw_p = raw_dir / "A.hi", raw_dir / "B.hi"
        kv_raw = run_probe(hi_a_raw_p, hi_b_raw_p)
        (EV / "probe-outputs" / "raw.txt").write_text(
            json.dumps(kv_raw, indent=2)
            + "\n--- A ---\n"
            + show_iface_usage(hi_a_raw_p)
            + "\n--- B ---\n"
            + show_iface_usage(hi_b_raw_p)
            + "\n"
        )
        results["cases"]["raw_absolute_I"] = {
            "stored_A": kv_raw.get("stored_baseline"),
            "stored_B": kv_raw.get("stored_check"),
            "recompute_A": kv_raw.get("recompute_baseline_as_is"),
            "recompute_B": kv_raw.get("recompute_check_as_is"),
            "A_self_consistent": truthy(kv_raw.get("baseline_consistent")),
            "B_self_consistent": truthy(kv_raw.get("check_as_is_matches_stored_check")),
            "hashes_differ": kv_raw.get("stored_baseline") != kv_raw.get("stored_check"),
            "n_tok_a_in_A": hi_a_raw_p.read_bytes().count(TOK_A.encode()),
            "n_tok_b_in_B": hi_b_raw_p.read_bytes().count(TOK_B.encode()),
            "sha256_A": hashlib.sha256(hi_a_raw_p.read_bytes()).hexdigest(),
            "sha256_B": hashlib.sha256(hi_b_raw_p.read_bytes()).hexdigest(),
        }

        # 2) simulated Nix stale — single artifact (B as scratch): rewrite TOK_B→TOK_A
        # (scratch→canonical), prove inconsistent; reverse restores B self-consistency.
        # Do not require stale recompute == A's hash (independent builds; Nix claim is
        # same-artifact token rewrite vs stored mi_iface_hash).
        stale_dir = EV / "fixtures" / "artifacts" / "nix_stale"
        stale_dir.mkdir(parents=True, exist_ok=True)
        b_bytes = hi_b_raw_p.read_bytes()
        stale = byte_subst(b_bytes, TOK_B, TOK_A)
        stale_p = stale_dir / "B_after_scratch_to_canonical.hi"
        stale_p.write_bytes(stale)
        kv_stale = run_probe(hi_a_raw_p, stale_p)
        restored = byte_subst(stale, TOK_A, TOK_B)
        restored_p = stale_dir / "B_reverse_restore.hi"
        restored_p.write_bytes(restored)
        kv_rest = run_probe(hi_a_raw_p, restored_p)
        neg = byte_subst(b_bytes, TOK_B, NEG)
        neg_p = stale_dir / "B_neg.hi"
        neg_p.write_bytes(neg)
        kv_neg = run_probe(hi_a_raw_p, neg_p)
        kv_id = run_probe(hi_a_raw_p, hi_b_raw_p)  # identity: unmodified B
        (EV / "probe-outputs" / "nix_stale.txt").write_text(
            json.dumps(
                {
                    "stale": kv_stale,
                    "restored": kv_rest,
                    "negative": kv_neg,
                    "identity_B": kv_id,
                },
                indent=2,
            )
            + "\n--- stale show-iface ---\n"
            + show_iface_usage(stale_p)
            + "\n--- restored show-iface ---\n"
            + show_iface_usage(restored_p)
            + "\n"
        )
        results["cases"]["simulated_nix_scratch_to_canonical"] = {
            "method": "equal-length TOK_B→TOK_A byte subst on raw B.hi (simulates Nix RewritingSink scratch→canonical); reverse TOK_A→TOK_B restores",
            "stored_stale": kv_stale.get("stored_check"),
            "recompute_stale_as_is": kv_stale.get("recompute_check_as_is"),
            "stale_self_consistent": truthy(kv_stale.get("check_as_is_matches_stored_check")),
            "stale_stored_equals_B_stored": kv_stale.get("stored_check")
            == results["cases"]["raw_absolute_I"]["stored_B"],
            "stale_usage_has_tok_a_not_b": stale.count(TOK_A.encode()) >= 1
            and stale.count(TOK_B.encode()) == 0,
            "reverse_restore_self_consistent": truthy(
                kv_rest.get("check_as_is_matches_stored_check")
            ),
            "reverse_restore_bytes_equal_B": restored == b_bytes,
            "n_tok_a_stale": stale.count(TOK_A.encode()),
            "n_tok_b_stale": stale.count(TOK_B.encode()),
            "sha256_stale": hashlib.sha256(stale).hexdigest(),
            "note": "stale_recompute need not equal independent A build hash; production analog is reverse-restore of same artifact (200000Z)",
        }
        results["controls"]["negative_deadbeef"] = {
            "self_consistent": truthy(kv_neg.get("check_as_is_matches_stored_check")),
            "recompute": kv_neg.get("recompute_check_as_is"),
            "stored": kv_neg.get("stored_check"),
            "expected_inconsistent": True,
        }
        results["controls"]["identity_unmodified_B"] = {
            "self_consistent": truthy(kv_id.get("check_as_is_matches_stored_check")),
            "stored": kv_id.get("stored_check"),
        }
        results["controls"]["identity_stale_noop_subst"] = {
            "unchanged": byte_subst(stale, TOK_A, TOK_A) == stale
        }

        # 3) optp stabilize directly (no --make source discovery)
        def stabilize_and_compile(tree: dict, label: str) -> tuple[Path, dict]:
            out = tree["out"]
            cwd = out
            macros = out / "build" / "autogen" / "cabal_macros.h"
            macros.parent.mkdir(parents=True, exist_ok=True)
            macros.write_text("/*m*/\n", encoding="utf-8")
            build = out / "build" / "optp"
            build.mkdir(parents=True, exist_ok=True)
            argv = [
                "-c",
                str(tree["src"]),
                "-cpp",
                "-outputdir",
                str(build),
                "-odir",
                str(build),
                "-hidir",
                str(build),
                "-I" + str(tree["inc"]),
                "-optP-include",
                "-optP" + str(macros),
            ]
            # Force stabilize path: need out_files non-empty — already have -optP
            # Call stabilize with writable roots
            roots = optp.writable_roots(str(cwd), str(out))
            created: list[str] = []
            new_argv, copyback, exec_cwd = optp.stabilize_out_rooted_includes_and_outdirs(
                argv, str(out), str(cwd), [str(cwd)], roots, created
            )
            incs = []
            hidir = str(build)
            i = 0
            while i < len(new_argv):
                a = new_argv[i]
                if a == "-I" and i + 1 < len(new_argv):
                    incs.append("-I" + new_argv[i + 1])
                    i += 2
                    continue
                if a.startswith("-I") and len(a) > 2:
                    incs.append(a)
                if a == "-hidir" and i + 1 < len(new_argv):
                    hidir = new_argv[i + 1]
                    if not os.path.isabs(hidir):
                        hidir = str(Path(cwd) / hidir)
                i += 1
            meta = {
                "includes": [x[2:] for x in incs],
                "hidir": hidir,
                "copyback_n": len(copyback),
                "exec_cwd": exec_cwd,
                "has_shadow": any(".p-det-optp-out-stable" in x for x in incs),
                "has_tok_in_I": any(tree["tok"] in x for x in incs),
            }
            # Stabilize may map -I to SHADOW without copying non-autogen includes;
            # materialize tracked header so CPP resolves (mirrors production materialize).
            for incflag in incs:
                rel = incflag[2:]
                dest_dir = Path(rel) if os.path.isabs(rel) else (Path(cwd) / rel)
                dest_dir.mkdir(parents=True, exist_ok=True)
                shutil.copy2(tree["inc"] / "hdr.h", dest_dir / "hdr.h")
            hi = compile_cpp(
                src=Path("src/M.hs"),
                include_argv=incs,
                hidir=Path(hidir),
                cwd=Path(cwd),
            )
            dest = EV / "fixtures" / "artifacts" / "optp_stabilize" / f"{label}.hi"
            dest.parent.mkdir(parents=True, exist_ok=True)
            dest.write_bytes(hi.read_bytes())
            (dest.parent / f"{label}_stabilize.json").write_text(
                json.dumps(meta, indent=2) + "\n"
            )
            return dest, meta

        hi_a_optp, meta_a = stabilize_and_compile(tree_a, "A")
        hi_b_optp, meta_b = stabilize_and_compile(tree_b, "B")
        kv_optp = run_probe(hi_a_optp, hi_b_optp)
        (EV / "probe-outputs" / "optp_stabilize.txt").write_text(
            json.dumps({"probe": kv_optp, "meta_a": meta_a, "meta_b": meta_b}, indent=2)
            + "\n--- A ---\n"
            + show_iface_usage(hi_a_optp)
            + "\n--- B ---\n"
            + show_iface_usage(hi_b_optp)
            + "\n"
        )
        nix_optp = byte_subst(hi_b_optp.read_bytes(), TOK_B, TOK_A)
        results["cases"]["optp_stabilize_relative_I"] = {
            "meta_a": meta_a,
            "meta_b": meta_b,
            "stored_A": kv_optp.get("stored_baseline"),
            "stored_B": kv_optp.get("stored_check"),
            "hashes_equal": kv_optp.get("stored_baseline") == kv_optp.get("stored_check"),
            "A_self_consistent": truthy(kv_optp.get("baseline_consistent")),
            "B_self_consistent": truthy(kv_optp.get("check_as_is_matches_stored_check")),
            "byte_identical_A_B": hi_a_optp.read_bytes() == hi_b_optp.read_bytes(),
            "n_tok_a_in_A": hi_a_optp.read_bytes().count(TOK_A.encode()),
            "n_tok_b_in_B": hi_b_optp.read_bytes().count(TOK_B.encode()),
            "nix_rewrite_noop": nix_optp == hi_b_optp.read_bytes(),
            "sha256_A": hashlib.sha256(hi_a_optp.read_bytes()).hexdigest(),
            "sha256_B": hashlib.sha256(hi_b_optp.read_bytes()).hexdigest(),
        }

        # 4) manual relative -I (same semantic as optp output)
        def manual_rel(tree: dict, label: str) -> Path:
            cwd = tree["out"]
            rel_inc = Path(".p-det-optp-out-stable") / "include"
            abs_rel = cwd / rel_inc
            abs_rel.mkdir(parents=True, exist_ok=True)
            shutil.copy2(tree["inc"] / "hdr.h", abs_rel / "hdr.h")
            hi = compile_cpp(
                src=Path("src/M.hs"),
                include_argv=["-I" + str(rel_inc)],
                hidir=tree["build"] / "manual_rel",
                cwd=cwd,
            )
            dest = EV / "fixtures" / "artifacts" / "manual_relative_I" / f"{label}.hi"
            dest.parent.mkdir(parents=True, exist_ok=True)
            dest.write_bytes(hi.read_bytes())
            return dest

        hi_a_rel = manual_rel(tree_a, "A")
        hi_b_rel = manual_rel(tree_b, "B")
        kv_rel = run_probe(hi_a_rel, hi_b_rel)
        (EV / "probe-outputs" / "manual_relative_I.txt").write_text(
            json.dumps(kv_rel, indent=2)
            + "\n--- A ---\n"
            + show_iface_usage(hi_a_rel)
            + "\n--- B ---\n"
            + show_iface_usage(hi_b_rel)
            + "\n"
        )
        results["cases"]["manual_relative_I"] = {
            "stored_A": kv_rel.get("stored_baseline"),
            "stored_B": kv_rel.get("stored_check"),
            "hashes_equal": kv_rel.get("stored_baseline") == kv_rel.get("stored_check"),
            "A_self_consistent": truthy(kv_rel.get("baseline_consistent")),
            "B_self_consistent": truthy(kv_rel.get("check_as_is_matches_stored_check")),
            "byte_identical_A_B": hi_a_rel.read_bytes() == hi_b_rel.read_bytes(),
            "n_tok_a_in_A": hi_a_rel.read_bytes().count(TOK_A.encode()),
            "n_tok_b_in_B": hi_b_rel.read_bytes().count(TOK_B.encode()),
            "nix_rewrite_noop": byte_subst(hi_b_rel.read_bytes(), TOK_B, TOK_A)
            == hi_b_rel.read_bytes(),
            "sha256_A": hashlib.sha256(hi_a_rel.read_bytes()).hexdigest(),
            "sha256_B": hashlib.sha256(hi_b_rel.read_bytes()).hexdigest(),
        }

        # 5) -optc/-optP ffile-prefix-map
        def prefix_map(tree: dict, label: str) -> Path:
            old = str(tree["inc"])
            # equal-length replacement prefix using fixed token root
            new = str(td / f"{'c'*32}-out" / "include")
            Path(new).mkdir(parents=True, exist_ok=True)
            shutil.copy2(tree["inc"] / "hdr.h", Path(new) / "hdr.h")
            hi = compile_cpp(
                src=Path("src/M.hs"),
                include_argv=["-I" + str(tree["inc"])],
                hidir=tree["build"] / "prefixmap",
                cwd=tree["out"],
                extra=[
                    f"-optc-ffile-prefix-map={old}={new}",
                    f"-optP-ffile-prefix-map={old}={new}",
                ],
            )
            dest = EV / "fixtures" / "artifacts" / "prefix_map" / f"{label}.hi"
            dest.parent.mkdir(parents=True, exist_ok=True)
            dest.write_bytes(hi.read_bytes())
            (dest.parent / f"{label}_map.txt").write_text(f"old={old}\nnew={new}\n")
            return dest

        hi_a_pm = prefix_map(tree_a, "A")
        hi_b_pm = prefix_map(tree_b, "B")
        kv_pm = run_probe(hi_a_pm, hi_b_pm)
        (EV / "probe-outputs" / "prefix_map.txt").write_text(
            json.dumps(kv_pm, indent=2)
            + "\n--- A ---\n"
            + show_iface_usage(hi_a_pm)
            + "\n--- B ---\n"
            + show_iface_usage(hi_b_pm)
            + "\n"
        )
        results["cases"]["optc_optP_ffile_prefix_map"] = {
            "stored_A": kv_pm.get("stored_baseline"),
            "stored_B": kv_pm.get("stored_check"),
            "hashes_equal": kv_pm.get("stored_baseline") == kv_pm.get("stored_check"),
            "A_self_consistent": truthy(kv_pm.get("baseline_consistent")),
            "B_self_consistent": truthy(kv_pm.get("check_as_is_matches_stored_check")),
            "n_tok_a_in_A": hi_a_pm.read_bytes().count(TOK_A.encode()),
            "n_tok_b_in_B": hi_b_pm.read_bytes().count(TOK_B.encode()),
            "sha256_A": hashlib.sha256(hi_a_pm.read_bytes()).hexdigest(),
            "sha256_B": hashlib.sha256(hi_b_pm.read_bytes()).hexdigest(),
            "note": "GHC 9.14 has no -ffile-prefix-map; tested -optc/-optP clang maps only",
        }

        # 6) no-CPP control
        def nocpp(tok: str) -> Path:
            out = td / f"nocpp-{tok}-out"
            src = out / "N.hs"
            build = out / "build"
            src.parent.mkdir(parents=True)
            src.write_text("module N where\nx :: Int\nx = 1\n", encoding="utf-8")
            hi = compile_cpp(
                src=src,
                include_argv=[],
                hidir=build,
                cwd=out,
                use_cpp=False,
            )
            dest = EV / "fixtures" / "artifacts" / "nocpp" / f"{tok}.hi"
            dest.parent.mkdir(parents=True, exist_ok=True)
            dest.write_bytes(hi.read_bytes())
            return dest

        hi_a_nc = nocpp(TOK_A)
        hi_b_nc = nocpp(TOK_B)
        kv_nc = run_probe(hi_a_nc, hi_b_nc)
        results["cases"]["no_cpp_control"] = {
            "stored_A": kv_nc.get("stored_baseline"),
            "stored_B": kv_nc.get("stored_check"),
            "hashes_equal": kv_nc.get("stored_baseline") == kv_nc.get("stored_check"),
            "byte_identical": hi_a_nc.read_bytes() == hi_b_nc.read_bytes(),
            "A_self_consistent": truthy(kv_nc.get("baseline_consistent")),
            "B_self_consistent": truthy(kv_nc.get("check_as_is_matches_stored_check")),
            "n_tok_a_in_A": hi_a_nc.read_bytes().count(TOK_A.encode()),
            "n_tok_b_in_B": hi_b_nc.read_bytes().count(TOK_B.encode()),
        }

    # Summarize lever
    optp_c = results["cases"]["optp_stabilize_relative_I"]
    rel_c = results["cases"]["manual_relative_I"]
    pm_c = results["cases"]["optc_optP_ffile_prefix_map"]
    results["lever_summary"] = {
        "raw_root_dependent_reproduced": results["cases"]["raw_absolute_I"][
            "hashes_differ"
        ]
        and results["cases"]["raw_absolute_I"]["A_self_consistent"]
        and results["cases"]["raw_absolute_I"]["B_self_consistent"],
        "nix_stale_reproduced": (
            not results["cases"]["simulated_nix_scratch_to_canonical"][
                "stale_self_consistent"
            ]
            and results["cases"]["simulated_nix_scratch_to_canonical"][
                "stale_stored_equals_B_stored"
            ]
            and results["cases"]["simulated_nix_scratch_to_canonical"][
                "reverse_restore_self_consistent"
            ]
            and results["cases"]["simulated_nix_scratch_to_canonical"][
                "reverse_restore_bytes_equal_B"
            ]
            and results["cases"]["simulated_nix_scratch_to_canonical"][
                "stale_usage_has_tok_a_not_b"
            ]
            and not results["controls"]["negative_deadbeef"]["self_consistent"]
            and results["controls"]["identity_unmodified_B"]["self_consistent"]
        ),
        "optp_stabilize_lever_works": optp_c["hashes_equal"]
        and optp_c["nix_rewrite_noop"]
        and optp_c["A_self_consistent"]
        and optp_c["B_self_consistent"],
        "manual_relative_I_lever_works": rel_c["hashes_equal"]
        and rel_c["nix_rewrite_noop"]
        and rel_c["A_self_consistent"]
        and rel_c["B_self_consistent"],
        "ffile_prefix_map_lever_works": pm_c["hashes_equal"],
        "no_cpp_path_independent": results["cases"]["no_cpp_control"]["hashes_equal"],
    }

    # Smallest successful lever
    if results["lever_summary"]["manual_relative_I_lever_works"]:
        results["smallest_successful_lever"] = {
            "id": "relative_I_pre_ghc",
            "mechanism": "Pass relative -I (as produced by optp stabilize_out_rooted_includes_and_outdirs / manual .p-det-optp-out-stable/include) before GHC so UsageFile records store-hash-free path; Nix scratch→canonical rewrite becomes a no-op on those strings; mi_iface_hash equal across synthetic roots and self-consistent.",
            "semantic_tradeoff": "UsageFile paths are cwd-relative shadow paths rather than absolute $out includes; recompilation checking depends on those relative strings remaining stable for the build's cwd/shadow layout. Does not change header contents. Absolute package-db includes not covered by this minimal -I rewrite remain vulnerable.",
            "exact_hashes": {
                "stored_A": rel_c["stored_A"],
                "stored_B": rel_c["stored_B"],
                "sha256_A": rel_c["sha256_A"],
                "sha256_B": rel_c["sha256_B"],
            },
            "also_shown_by_optp_stabilize": results["lever_summary"][
                "optp_stabilize_lever_works"
            ],
        }
    elif results["lever_summary"]["optp_stabilize_lever_works"]:
        results["smallest_successful_lever"] = {
            "id": "optp_stabilize_relative_I",
            "mechanism": "optp.stabilize_out_rooted_includes_and_outdirs before GHC",
            "semantic_tradeoff": "Same as relative -I; requires out_optP/stabilize eligibility.",
            "exact_hashes": {
                "stored_A": optp_c["stored_A"],
                "stored_B": optp_c["stored_B"],
            },
        }
    else:
        results["smallest_successful_lever"] = None

    out = EV / "fixtures" / "fixture-results.json"
    out.write_text(json.dumps(results, indent=2) + "\n")
    print(json.dumps(results["lever_summary"], indent=2))
    print("smallest:", json.dumps(results.get("smallest_successful_lever"), indent=2))


if __name__ == "__main__":
    main()
