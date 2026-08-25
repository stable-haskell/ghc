#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Reproduce flags fingerprints from Cabal-rendered LBI argv (capture-only)."""
from __future__ import annotations

import hashlib
import json
import os
import re
import shutil
import subprocess
import tempfile
import time
from pathlib import Path

EV = Path(__file__).resolve().parent
REPO = EV.parents[3]
BASE = Path("/nix/store/1jsdhs6s2wzq7ip8j4qc8ka66ahh39vy-ghc-jvm-native-oracle-9.14")
CHECK = Path(
    REPO
    / ".cache/forensics/wire-19/vpfkzw57j6m2diqwrziyjzgwqyn08f0b-ghc-jvm-native-oracle-9.14"
)
GHC = BASE / "bin/ghc"
SRC = Path("/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source")
TIMEOUT_S = 60
WIRE19 = {
    "dummy_base": "d5aff65cbc0bec99e0c427408e493e15",
    "dummy_check": "ad5e2fcd4a885e8dd6d8f3d6b5661d54",
    "prelude_base": "11e6bb7c86da9fed04626ab302a0245e",
    "prelude_check": "91ff9e96205421c0e1ca88b0584a1f6e",
}
FP_RE = re.compile(r"flags:\s*fingerprint:\s*(\S+)")


def strip_env() -> dict[str, str]:
    return {
        k: v
        for k, v in os.environ.items()
        if not any(
            x in k.upper()
            for x in ("KEY", "TOKEN", "SECRET", "PASSWORD", "CREDENTIAL", "SSH_AUTH")
        )
    }


def run(cmd: list[str], cwd: Path) -> dict:
    t0 = time.time()
    env = strip_env()
    env["HOME"] = str(cwd / "home")
    (cwd / "home").mkdir(exist_ok=True)
    try:
        p = subprocess.run(
            cmd,
            cwd=str(cwd),
            env=env,
            capture_output=True,
            text=True,
            timeout=TIMEOUT_S,
            check=False,
        )
        return {
            "rc": p.returncode,
            "stdout": p.stdout,
            "stderr": p.stderr,
            "wall_s": round(time.time() - t0, 3),
            "timeout": False,
        }
    except subprocess.TimeoutExpired as e:
        return {
            "rc": None,
            "stdout": (e.stdout or b"").decode() if isinstance(e.stdout, bytes) else "",
            "stderr": (e.stderr or b"").decode() if isinstance(e.stderr, bytes) else "",
            "wall_s": round(time.time() - t0, 3),
            "timeout": True,
        }


def load_argv(path: Path) -> list[str]:
    return [ln for ln in path.read_text(encoding="utf-8").splitlines() if ln != ""]


def classify_iface_fields(argv: list[str]) -> dict:
    """Classify argv tokens that map into fingerprintDynFlags / IfaceDynFlags."""
    out = {
        "optP_include_paths": [],
        "optP_other": [],
        "include_I": [],
        "outputdir": None,
        "odir": None,
        "hidir": None,
        "stubdir": None,
        "import_i": [],
        "package_db": [],
        "this_unit_id": None,
        "language": None,
        "extensions": [],
        "optimisation": None,
        "other_flags": [],
    }
    i = 0
    while i < len(argv):
        a = argv[i]
        if a == "-optP-include" and i + 1 < len(argv):
            out["optP_include_paths"].append(argv[i + 1])
            i += 2
            continue
        if a.startswith("-optP"):
            out["optP_other"].append(a)
            i += 1
            continue
        if a.startswith("-I"):
            out["include_I"].append(a[2:] if len(a) > 2 else argv[i + 1])
            i += 1 if len(a) > 2 else 2
            continue
        if a == "-outputdir" and i + 1 < len(argv):
            out["outputdir"] = argv[i + 1]
            i += 2
            continue
        if a == "-odir" and i + 1 < len(argv):
            out["odir"] = argv[i + 1]
            i += 2
            continue
        if a == "-hidir" and i + 1 < len(argv):
            out["hidir"] = argv[i + 1]
            i += 2
            continue
        if a == "-stubdir" and i + 1 < len(argv):
            out["stubdir"] = argv[i + 1]
            i += 2
            continue
        if a == "-i":
            out["import_i"].append("")
            i += 1
            continue
        if a.startswith("-i"):
            out["import_i"].append(a[2:])
            i += 1
            continue
        if a == "-package-db" and i + 1 < len(argv):
            out["package_db"].append(argv[i + 1])
            i += 2
            continue
        if a == "-this-unit-id" and i + 1 < len(argv):
            out["this_unit_id"] = argv[i + 1]
            i += 2
            continue
        if a.startswith("-X"):
            if a == "-XHaskell2010" or a.startswith("-XHaskell"):
                out["language"] = a
            else:
                out["extensions"].append(a)
            i += 1
            continue
        if a in ("-O", "-O0", "-O1", "-O2"):
            out["optimisation"] = a
            i += 1
            continue
        out["other_flags"].append(a)
        i += 1
    out["hashed_into_flags_fp"] = {
        "includes_from_I_and_stub_outputdir": True,
        "opt_P_signature_from_optP_strings": True,
        "language_exts": True,
        "codegen_general_flags": True,
        "importPaths_i": False,
        "odir_hidir_as_ifacePaths": False,
        "package_db": False,
        "note": (
            "ifacePaths only hcSuf; -i omitted; -outputdir/-stubdir still affect "
            "includes via setStubDir/addGlobalInclude"
        ),
    }
    return out


def try_compile(label: str, argv: list[str], src_name: str, module_hi: str) -> dict:
    with tempfile.TemporaryDirectory(prefix=f"w19-repro-{label}-") as td:
        work = Path(td)
        shutil.copy2(SRC / "libraries/ghc-prim/Dummy.hs", work / "Dummy.hs")
        # Prelude needs base sources + huge deps; only attempt Dummy here from LBI.
        writable = work / "writable-out"
        writable.mkdir()
        # Strategy A: exact argv (store outdirs read-only now)
        cmd_a = [str(GHC), "-c", src_name, "-fwrite-if-self-recomp-flags", *argv]
        r_a = run(cmd_a, work)
        result = {
            "label": label,
            "strategy_exact": {
                "rc": r_a["rc"],
                "timeout": r_a["timeout"],
                "wall_s": r_a["wall_s"],
                "stderr_tail": (r_a["stderr"] or "")[-600:],
            },
        }
        # Strategy B: keep optP/I strings; redirect outputdirs to writable clone path
        # that embeds the same trailing relative suffix (cannot match absolute store path).
        argv_b: list[str] = []
        skip = 0
        store_build = (
            str(BASE)
            + "/stage2/build/host/aarch64-apple-darwin/ghc-prim-0.13.1/build"
        )
        for i, a in enumerate(argv):
            if skip:
                skip -= 1
                continue
            if a in ("-outputdir", "-odir", "-hidir", "-stubdir") and i + 1 < len(argv):
                argv_b.extend([a, str(writable)])
                skip = 1
                continue
            if a.startswith("-hiedir"):
                continue
            if a == "-hiedir" and i + 1 < len(argv):
                skip = 1
                continue
            argv_b.append(a)
        cmd_b = [str(GHC), "-c", src_name, "-fwrite-if-self-recomp-flags", *argv_b]
        r_b = run(cmd_b, work)
        hi = writable / module_hi
        parsed = None
        if hi.is_file():
            show = run([str(GHC), "--show-iface", str(hi)], work)
            m = FP_RE.search(show["stdout"])
            parsed = {
                "flags_fingerprint": m.group(1) if m else None,
                "has_detailed": "cpp-options:" in show["stdout"],
            }
            dump = EV / "micro" / f"{label}.iface.txt"
            dump.write_text(show["stdout"], encoding="utf-8")
            parsed["iface_dump"] = str(dump.relative_to(REPO))
        result["strategy_writable_outdir"] = {
            "rc": r_b["rc"],
            "timeout": r_b["timeout"],
            "wall_s": r_b["wall_s"],
            "stderr_tail": (r_b["stderr"] or "")[-600:],
            "hi_exists": hi.is_file(),
            "parsed": parsed,
            "note": (
                "outputdir/odir/hidir/stubdir redirected to writable temp; "
                "optP-include and -I paths keep LBI absolute store strings. "
                "Stub include path therefore differs from production LBI outdir."
            ),
            "replaced_store_build": store_build,
        }
        # Strategy C: exact LBI paths for hashed members; only -ohi/-o writable
        argv_c = list(argv)
        ohi = work / "Dummy.ohi.hi"
        obj = work / "Dummy.o"
        cmd_c = [
            str(GHC),
            "-c",
            src_name,
            "-fwrite-if-self-recomp-flags",
            *argv_c,
            "-ohi",
            str(ohi),
            "-o",
            str(obj),
        ]
        r_c = run(cmd_c, work)
        parsed_c = None
        if ohi.is_file():
            show = run([str(GHC), "--show-iface", str(ohi)], work)
            m = FP_RE.search(show["stdout"])
            parsed_c = {
                "flags_fingerprint": m.group(1) if m else None,
                "has_detailed": "cpp-options:" in show["stdout"],
            }
            dump = EV / "micro" / f"{label}-ohi.iface.txt"
            dump.write_text(show["stdout"], encoding="utf-8")
            parsed_c["iface_dump"] = str(dump.relative_to(REPO))
        result["strategy_ohi_override"] = {
            "rc": r_c["rc"],
            "timeout": r_c["timeout"],
            "wall_s": r_c["wall_s"],
            "stderr_tail": (r_c["stderr"] or "")[-600:],
            "hi_exists": ohi.is_file(),
            "parsed": parsed_c,
            "note": "Keeps LBI -outputdir/-stubdir/-I/-optP; redirects .hi/.o via -ohi/-o",
        }
        return result


def main() -> int:
    assert GHC.is_file()
    (EV / "micro").mkdir(exist_ok=True)
    (EV / "forensics").mkdir(exist_ok=True)

    # Setup replay viability
    setup_replay = {
        "cabal_install": "/nix/store/psw1xriwr6fj4pf91wych1kizc75dcdj-cabal-install-3.17.0.1/bin/cabal",
        "cabal_version": "3.17.0.1",
        "setup_config_header_compiler_field": "ghc-9.8 (Cabal library System.Info, not target GHC)",
        "target_compiler_in_lbi": "ghc-9.14",
        "ghc_prim_setup_binary_present": False,
        "package_source_tree_in_preserved_out": False,
        "package_source_in_ghc_src_pin": str(SRC / "libraries/ghc-prim"),
        "direct_setup_replay_viable": False,
        "reason": (
            "No ghc-prim Setup executable in preserved trees; package source dir only "
            "exists in vanished sandbox (and ghc-src pin). LBI build paths are final "
            "store paths (read-only now). Preferred path: Cabal LBI deserialize + "
            "renderGhcOptions (done)."
        ),
    }
    (EV / "forensics/setup-replay-viability.json").write_text(
        json.dumps(setup_replay, indent=2) + "\n", encoding="utf-8"
    )

    results = {}
    for side in ("baseline", "check"):
        for pkg in ("ghc-prim", "base"):
            argv_path = EV / "captures" / side / f"{pkg}.argv.txt"
            argv = load_argv(argv_path)
            classified = classify_iface_fields(argv)
            (EV / "captures" / side / f"{pkg}.iface-fields.json").write_text(
                json.dumps(classified, indent=2) + "\n", encoding="utf-8"
            )
            results[f"{side}:{pkg}:argv_sha256"] = hashlib.sha256(
                argv_path.read_bytes()
            ).hexdigest()
            results[f"{side}:{pkg}:classified"] = classified

    # Argv equality
    results["ghc_prim_baseline_argv_equals_check"] = load_argv(
        EV / "captures/baseline/ghc-prim.argv.txt"
    ) == load_argv(EV / "captures/check/ghc-prim.argv.txt")
    results["base_baseline_argv_equals_check"] = load_argv(
        EV / "captures/baseline/base.argv.txt"
    ) == load_argv(EV / "captures/check/base.argv.txt")

    # Reproduce Dummy only (single module in ghc-prim)
    argv = load_argv(EV / "captures/baseline/ghc-prim.argv.txt")
    repro = try_compile("dummy_from_lbi_argv", argv, "Dummy.hs", "Dummy.hi")
    results["dummy_repro"] = repro

    fps = {}
    for strat in ("strategy_writable_outdir", "strategy_ohi_override"):
        p = (repro.get(strat) or {}).get("parsed") or {}
        fps[strat] = p.get("flags_fingerprint")
    results["reproduced_fps"] = fps
    results["matched_wire19"] = {
        k: [s for s, fp in fps.items() if fp == target]
        for k, target in WIRE19.items()
    }
    results["any_wire19_match"] = any(results["matched_wire19"][k] for k in WIRE19)
    results["cause_named"] = False
    results["wire19_targets"] = WIRE19

    # Diffing note for baseline vs check LBI
    results["diagnostic_verdict"] = {
        "lbi_argv_recovered": True,
        "baseline_check_lbi_argv_identical": results["ghc_prim_baseline_argv_equals_check"],
        "implies": (
            "Preserved setup-config LBI for ghc-prim/base renders identical Cabal "
            "compile argv on baseline and check (both embed out 1jsdhs6s paths). "
            "Therefore preserved LBI cannot by itself explain Dummy/Prelude flags-fp "
            "drift between the two realizations; compile-time DynFlags must have "
            "differed from (or beyond) this persisted LBI for at least one build "
            "(e.g. sandbox/$out path used at compile time then not reflected in "
            "saved setup-config buildDir)."
        ),
        "smallest_missing_prerequisite_if_unmatched": (
            "A compile-time argv capture (intercepting GHC wrapper / response-file "
            "dump) from both realizations, or -fwrite-if-self-recomp-flags detail on "
            "the preserved .hi files; LBI alone is insufficient when both sides "
            "serialize identical build paths."
        ),
    }

    (EV / "micro/repro-results.json").write_text(
        json.dumps(results, indent=2) + "\n", encoding="utf-8"
    )
    print(json.dumps({
        "argv_identical": results["ghc_prim_baseline_argv_equals_check"],
        "fps": fps,
        "matched": results["matched_wire19"],
        "exact_rc": repro["strategy_exact"]["rc"],
        "ohi_rc": repro["strategy_ohi_override"]["rc"],
        "writable_rc": repro["strategy_writable_outdir"]["rc"],
    }, indent=2))
    return 0


if __name__ == "__main__":
    # Fix REPO parents: evidence/011500Z -> parents[3] is repo
    raise SystemExit(main())
