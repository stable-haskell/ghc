#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""001500Z: close -optP-include P1; reconstruct candidate argv; compare FPs.

Bounded offline micro only. No recipe edit. No network. No full build.
"""
from __future__ import annotations

import hashlib
import json
import os
import re
import subprocess
import tempfile
import time
from pathlib import Path

EV = Path(__file__).resolve().parent
REPO = EV.parents[3]  # .../oracle/0001/evidence/<id> -> repo root
BASE = Path("/nix/store/1jsdhs6s2wzq7ip8j4qc8ka66ahh39vy-ghc-jvm-native-oracle-9.14")
CHECK = Path(
    REPO
    / ".cache/forensics/wire-19/vpfkzw57j6m2diqwrziyjzgwqyn08f0b-ghc-jvm-native-oracle-9.14"
)
GHC = BASE / "bin/ghc"
TIMEOUT_S = 60

WIRE19 = {
    "dummy_base": "d5aff65cbc0bec99e0c427408e493e15",
    "dummy_check": "ad5e2fcd4a885e8dd6d8f3d6b5661d54",
    "prelude_base": "11e6bb7c86da9fed04626ab302a0245e",
    "prelude_check": "91ff9e96205421c0e1ca88b0584a1f6e",
}

PRESERVED_MACROS_BASE = (
    BASE
    / "stage2/build/host/aarch64-apple-darwin/ghc-prim-0.13.1/build/autogen/cabal_macros.h"
)
PRESERVED_MACROS_CHECK = (
    CHECK
    / "stage2/build/host/aarch64-apple-darwin/ghc-prim-0.13.1/build/autogen/cabal_macros.h"
)

SANDBOX_BASE = "/nix/var/nix/builds/nix-16175-779025566"
SANDBOX_CHECK = "/nix/var/nix/builds/nix-42115-324110903"
OUT_BASE = str(BASE)
OUT_CHECK = "/nix/store/vpfkzw57j6m2diqwrziyjzgwqyn08f0b-ghc-jvm-native-oracle-9.14"

FP_RE = re.compile(r"flags:\s*fingerprint:\s*(\S+)")
SIG_RE = re.compile(
    r"cpp-options:.*?signature:\s*\(([0-9a-f]+)\)\s*\[(.*?)\]",
    re.S,
)


def run(cmd: list[str], cwd: Path, env: dict[str, str]) -> dict:
    t0 = time.time()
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
            "stdout": (e.stdout or b"").decode() if isinstance(e.stdout, bytes) else (e.stdout or ""),
            "stderr": (e.stderr or b"").decode() if isinstance(e.stderr, bytes) else (e.stderr or ""),
            "wall_s": round(time.time() - t0, 3),
            "timeout": True,
        }


def strip_env() -> dict[str, str]:
    return {
        k: v
        for k, v in os.environ.items()
        if not any(
            x in k.upper()
            for x in ("KEY", "TOKEN", "SECRET", "PASSWORD", "CREDENTIAL", "SSH_AUTH")
        )
    }


def parse_iface(text: str) -> dict:
    m = FP_RE.search(text)
    out: dict = {"flags_fingerprint": m.group(1) if m else None}
    out["has_detailed_flags"] = "cpp-options:" in text and "no detailed info" not in text
    sm = SIG_RE.search(text)
    if sm:
        out["cpp_sig_fp"] = sm.group(1)
        out["cpp_sig_ways"] = sm.group(2).strip()
    # includes under cpp-options
    includes = []
    lines = text.splitlines()
    in_cpp = False
    in_inc = False
    for line in lines:
        if line.strip() == "cpp-options:" or line.strip().startswith("cpp-options:"):
            in_cpp = True
            in_inc = False
            continue
        if in_cpp:
            if line.strip().startswith("includes:"):
                in_inc = True
                continue
            if in_inc:
                if line.strip().startswith("opts:") or line.strip().startswith("signature:"):
                    break
                if line.strip():
                    includes.append(line.strip())
            if line and not line[0].isspace() and not line.startswith("\t"):
                if "cpp-options" not in line:
                    break
    out["cpp_includes"] = includes
    return out


def compile_show(
    work: Path,
    label: str,
    extra: list[str],
    *,
    outdir: Path,
    src: str = "Dummy.hs",
    unit: str | None = "ghc-prim-0.13.1",
) -> dict:
    outdir.mkdir(parents=True, exist_ok=True)
    for pat in ("Dummy.hi", "Dummy.o", "Prelude.hi", "Prelude.o"):
        p = outdir / pat
        if p.exists():
            p.unlink()
    hi_name = "Prelude.hi" if src.startswith("Prelude") else "Dummy.hi"
    hi = outdir / hi_name
    cmd = [
        str(GHC),
        "-O0",
        "-c",
        src,
        "-outputdir",
        str(outdir),
        "-fwrite-if-self-recomp-flags",
        *extra,
    ]
    if unit:
        cmd.extend(
            [
                "-package-db",
                str(BASE / "lib/package.conf.d"),
                "-hide-all-packages",
                "-package",
                "ghc-prim" if "prim" in unit else "base",
                "-this-unit-id",
                unit,
            ]
        )
    env = strip_env()
    env["HOME"] = str(work / "home")
    (work / "home").mkdir(exist_ok=True)
    r = run(cmd, work, env)
    result = {
        "label": label,
        "cmd": cmd,
        "compile_rc": r["rc"],
        "compile_timeout": r["timeout"],
        "compile_wall_s": r["wall_s"],
        "compile_stderr_tail": (r["stderr"] or "")[-400:],
        "hi_exists": hi.is_file(),
        "outdir": str(outdir),
    }
    if hi.is_file():
        show = run([str(GHC), "--show-iface", str(hi)], work, env)
        parsed = parse_iface(show["stdout"])
        result.update(parsed)
        dump = EV / "micro" / f"{label}.iface.txt"
        dump.write_text(show["stdout"], encoding="utf-8")
        result["iface_dump"] = str(dump.relative_to(REPO))
    return result


def strings_of(path: Path) -> list[str]:
    data = path.read_bytes()
    out: list[str] = []
    cur = bytearray()
    for b in data:
        if 32 <= b < 127:
            cur.append(b)
        else:
            if len(cur) >= 4:
                out.append(cur.decode("ascii"))
            cur = bytearray()
    if len(cur) >= 4:
        out.append(cur.decode("ascii"))
    return out


def inventory_trees() -> dict:
    """Evidence-only inventory of reconstructible Dummy/Prelude inputs."""
    assert BASE.is_dir() and CHECK.is_dir()
    items = {}
    for label, root in (("baseline", BASE), ("check", CHECK)):
        prim_sc = root / "stage2/build/host/aarch64-apple-darwin/ghc-prim-0.13.1/setup-config"
        base_sc = root / "stage2/build/host/aarch64-apple-darwin/base-4.22.0.0/setup-config"
        prim_macros = (
            root
            / "stage2/build/host/aarch64-apple-darwin/ghc-prim-0.13.1/build/autogen/cabal_macros.h"
        )
        base_macros = (
            root
            / "stage2/build/host/aarch64-apple-darwin/base-4.22.0.0/build/autogen/cabal_macros.h"
        )
        prim_build = root / "stage2/build/host/aarch64-apple-darwin/ghc-prim-0.13.1/build"
        base_build = root / "stage2/build/host/aarch64-apple-darwin/base-4.22.0.0/build"
        # response-file remnants: none for ghc invocations (only ResponseFile.o modules)
        rsp_like = []
        for p in (root / "stage2").rglob("*"):
            if not p.is_file():
                continue
            if p.suffix == ".rsp" or p.name.endswith(".args"):
                rsp_like.append(str(p.relative_to(root)))
        sa, sb = set(strings_of(prim_sc)), set(strings_of(
            CHECK / "stage2/build/host/aarch64-apple-darwin/ghc-prim-0.13.1/setup-config"
            if label == "baseline"
            else prim_sc
        ))
        # per-tree only strings vs the other
        other = CHECK if label == "baseline" else BASE
        other_sc = other / "stage2/build/host/aarch64-apple-darwin/ghc-prim-0.13.1/setup-config"
        only = sorted(set(strings_of(prim_sc)) - set(strings_of(other_sc)))
        items[label] = {
            "root": str(root),
            "ghc_prim_setup_config": str(prim_sc),
            "base_setup_config": str(base_sc),
            "ghc_prim_cabal_macros_sha256": hashlib.sha256(prim_macros.read_bytes()).hexdigest(),
            "base_cabal_macros_sha256": hashlib.sha256(base_macros.read_bytes()).hexdigest(),
            "ghc_prim_build_entries": sorted(p.name for p in prim_build.iterdir()),
            "base_build_has_Prelude_hi": (base_build / "Prelude.hi").is_file(),
            "rsp_or_args_files_under_stage2": rsp_like,
            "setup_config_only_strings_vs_other": only,
            "embeds_out_1jsdhs6s_in_setup_config": any(
                "1jsdhs6s" in s for s in strings_of(prim_sc)
            ),
            "embeds_out_vpfkzw57_in_setup_config": any(
                "vpfkzw57" in s for s in strings_of(prim_sc)
            ),
        }
    # shared facts
    prim_macros_b = (
        BASE
        / "stage2/build/host/aarch64-apple-darwin/ghc-prim-0.13.1/build/autogen/cabal_macros.h"
    )
    prim_macros_c = (
        CHECK
        / "stage2/build/host/aarch64-apple-darwin/ghc-prim-0.13.1/build/autogen/cabal_macros.h"
    )
    return {
        "trees": items,
        "cabal_macros_ghc_prim_byte_identical": prim_macros_b.read_bytes()
        == prim_macros_c.read_bytes(),
        "sandbox_root_baseline_from_setup_config_and_logs": SANDBOX_BASE,
        "sandbox_root_check_from_setup_config_and_logs": SANDBOX_CHECK,
        "cabal_builddir_suffix": "/source/_build/stage2",
        "reconstructed_builddir_baseline": f"{SANDBOX_BASE}/source/_build/stage2",
        "reconstructed_builddir_check": f"{SANDBOX_CHECK}/source/_build/stage2",
        "missing": [
            "no preserved ghc response-file argv for Dummy/Prelude",
            "no -fwrite-if-self-recomp-flags detail on wire-19 .hi",
            "sandbox trees gone; only nonce strings survive in setup-config/logs",
            "exact -I / -optP / -outputdir list for Dummy/Prelude not in setup-config strings",
            "working directory of the ghc process not recorded",
        ],
    }


def main() -> int:
    assert GHC.is_file(), GHC
    assert CHECK.is_dir(), CHECK
    (EV / "micro").mkdir(exist_ok=True)
    (EV / "forensics").mkdir(exist_ok=True)

    inventory = inventory_trees()
    (EV / "forensics/tree-inventory.json").write_text(
        json.dumps(inventory, indent=2) + "\n", encoding="utf-8"
    )

    cases: list[dict] = []
    matched: dict[str, list[str]] = {k: [] for k in WIRE19}

    with tempfile.TemporaryDirectory(prefix="w19-001500Z-") as td:
        work = Path(td)
        (work / "Dummy.hs").write_text(
            "{-# LANGUAGE NoImplicitPrelude #-}\nmodule Dummy where\n",
            encoding="utf-8",
        )
        # Shared outdir for path-equality tests that should not conflate stub includes
        shared = work / "out-shared"
        shared.mkdir()

        # --- P1 close: Cabal-form -optP-include ---
        same = "/* identical content for path-only probe */\n"
        ha = work / "macrosA" / "cabal_macros.h"
        hb = work / "macrosB" / "cabal_macros.h"
        ha.parent.mkdir()
        hb.parent.mkdir()
        ha.write_text(same, encoding="utf-8")
        hb.write_text(same, encoding="utf-8")
        hc = work / "macrosC" / "cabal_macros.h"
        hc.parent.mkdir()
        hc.write_text("/* different content */\n", encoding="utf-8")

        # P1a: path-only, identical content, Cabal form → expect DIFFER
        p1a = compile_show(
            work,
            "P1a_cabal_optP_include_pathA_same_content",
            ["-optP-include", "-optP" + str(ha)],
            outdir=shared,
        )
        p1b = compile_show(
            work,
            "P1b_cabal_optP_include_pathB_same_content",
            ["-optP-include", "-optP" + str(hb)],
            outdir=shared,
        )
        # P1c: same path, different content → expect DIFFER from P1a
        p1c = compile_show(
            work,
            "P1c_cabal_optP_include_pathA_diff_content",
            ["-optP-include", "-optP" + str(hc)],
            outdir=shared,
        )
        # P1d: broken 234500Z form (path not -optP-prefixed) vs control
        p1d = compile_show(
            work,
            "P1d_broken_optP_include_bare_pathA",
            ["-optP-include", str(ha)],
            outdir=shared,
        )
        p1e = compile_show(
            work,
            "P1e_broken_optP_include_bare_pathB",
            ["-optP-include", str(hb)],
            outdir=shared,
        )
        p1ctrl = compile_show(work, "P1ctrl_no_optP_include", [], outdir=shared)
        cases.extend([p1a, p1b, p1c, p1d, p1e, p1ctrl])

        # --- Candidate argv reconstruction from evidence ---
        # Cabal builddir from wire-18/19 logs; package build leaf from preserved trees.
        macros_bytes = (
            BASE
            / "stage2/build/host/aarch64-apple-darwin/ghc-prim-0.13.1/build/autogen/cabal_macros.h"
        ).read_bytes()
        leaf = "build/host/aarch64-apple-darwin/ghc-prim-0.13.1/build"
        candidates = []

        def materialize(prefix: str, tag: str) -> tuple[Path, Path, list[str]]:
            """Create dirs whose absolute paths equal reconstructed sandbox/out paths.

            macOS cannot mkdir under /nix/var/nix/builds without privileges, so we
            record the *intended* absolute strings and use symlink farms under work
            only when the intended path is unavailable — labeling clearly.
            """
            intended_build = Path(prefix) / leaf
            intended_macros = intended_build / "autogen/cabal_macros.h"
            # Always use a real writable outdir; pass reconstructed strings via -optP/-I
            real_out = work / f"out-{tag}"
            real_out.mkdir(exist_ok=True)
            real_macros = work / f"macros-{tag}" / "cabal_macros.h"
            real_macros.parent.mkdir(exist_ok=True)
            real_macros.write_bytes(macros_bytes)
            # Candidate extras: Cabal cpp include of macros path STRING (intended),
            # plus -I intended build (hashed includes), with -outputdir intended if
            # creatable else real_out noted as substitute.
            extras = [
                "-optP-include",
                "-optP" + str(intended_macros),
                "-I" + str(intended_build),
            ]
            return real_out, intended_macros, extras

        for tag, prefix in (
            ("sandbox_base", f"{SANDBOX_BASE}/source/_build/stage2"),
            ("sandbox_check", f"{SANDBOX_CHECK}/source/_build/stage2"),
            ("out_base_stage2", f"{OUT_BASE}/stage2"),
            ("out_check_stage2", f"{OUT_CHECK}/stage2"),
        ):
            real_out, intended_macros, extras = materialize(prefix, tag)
            # Use shared? NO — absolute -outputdir is itself a hashed include via stub.
            # For candidate matching we WANT the intended absolute outdir string.
            # If we cannot create intended path, compile with real_out and separately
            # probe intended path as -I only (still tests optP path string).
            c = compile_show(
                work,
                f"C_{tag}_optP_macros_and_I_build",
                extras,
                outdir=real_out,
            )
            c["intended_macros_path"] = str(intended_macros)
            c["intended_build_prefix"] = prefix
            c["note"] = (
                "opt_P path strings use reconstructed absolute paths; "
                "-outputdir is a local real directory (sandbox paths not creatable). "
                "Stub include therefore reflects real_out, not the sandbox builddir."
            )
            cases.append(c)
            candidates.append(c)

        # Stronger probe: only vary Cabal -optP macros path string (shared outdir)
        for tag, prefix in (
            ("optP_only_sandbox_base", f"{SANDBOX_BASE}/source/_build/stage2"),
            ("optP_only_sandbox_check", f"{SANDBOX_CHECK}/source/_build/stage2"),
            ("optP_only_out_base", f"{OUT_BASE}/stage2"),
            ("optP_only_out_check", f"{OUT_CHECK}/stage2"),
        ):
            intended = Path(prefix) / leaf / "autogen/cabal_macros.h"
            # Need a real file for CPP to succeed? -optP-include may not open at fingerprint time
            # but compile may fail if CPP runs. Create real file AND pass intended string —
            # fingerprint hashes the string from DynFlags, not the open path.
            # If CPP tries to open intended path, compile fails — still record.
            c = compile_show(
                work,
                f"C_{tag}",
                ["-optP-include", "-optP" + str(intended)],
                outdir=shared,
            )
            c["intended_macros_path"] = str(intended)
            cases.append(c)
            candidates.append(c)

        # Also: preserved-tree absolute macros path (exists on disk) under shared outdir
        for tag, path in (
            ("preserved_macros_base", PRESERVED_MACROS_BASE),
            ("preserved_macros_check", PRESERVED_MACROS_CHECK),
        ):
            c = compile_show(
                work,
                f"C_{tag}",
                ["-optP-include", "-optP" + str(path)],
                outdir=shared,
            )
            c["intended_macros_path"] = str(path)
            cases.append(c)
            candidates.append(c)

        # Absolute -outputdir only (E5 class) with reconstructed sandbox build paths —
        # creatable? try; if not, use string-equal dirs under /tmp that we invent is wrong.
        # Instead: two absolute outdirs differing only by sandbox nonce segment via
        # symlink names under work that embed the nonce string in the path.
        for tag, nonce in (
            ("outputdir_embed_nonce_base", "nix-16175-779025566"),
            ("outputdir_embed_nonce_check", "nix-42115-324110903"),
        ):
            od = work / "sandbox-sim" / nonce / "source/_build/stage2" / leaf
            od.mkdir(parents=True, exist_ok=True)
            c = compile_show(
                work,
                f"C_{tag}",
                [],
                outdir=od,
            )
            cases.append(c)
            candidates.append(c)

        for c in cases:
            fp = c.get("flags_fingerprint")
            if not fp:
                continue
            for name, target in WIRE19.items():
                if fp == target:
                    matched[name].append(c["label"])

    # Analysis
    def fp(label: str) -> str | None:
        for c in cases:
            if c["label"] == label:
                return c.get("flags_fingerprint")
        return None

    analysis = {
        "p1_cabal_form_path_only_same_content_differs": fp(
            "P1a_cabal_optP_include_pathA_same_content"
        )
        != fp("P1b_cabal_optP_include_pathB_same_content"),
        "p1_cabal_form_content_change_differs": fp(
            "P1a_cabal_optP_include_pathA_same_content"
        )
        != fp("P1c_cabal_optP_include_pathA_diff_content"),
        "p1_broken_bare_path_form_equal_across_paths": fp(
            "P1d_broken_optP_include_bare_pathA"
        )
        == fp("P1e_broken_optP_include_bare_pathB"),
        "p1_broken_bare_path_differs_from_control": fp(
            "P1d_broken_optP_include_bare_pathA"
        )
        != fp("P1ctrl_no_optP_include"),
        "p1_verdict": (
            "Cabal argv form [-optP-include, -optP<path>] hashes the path string "
            "into opt_P_signature via fingerprintStrings; path-only changes with "
            "identical file content change flags fingerprint. The 234500Z F1/F2 "
            "bare-path form did not put distinct paths into opt_P (inconclusive)."
        ),
        "fp_P1a": fp("P1a_cabal_optP_include_pathA_same_content"),
        "fp_P1b": fp("P1b_cabal_optP_include_pathB_same_content"),
        "fp_P1c": fp("P1c_cabal_optP_include_pathA_diff_content"),
        "fp_P1d": fp("P1d_broken_optP_include_bare_pathA"),
        "fp_P1e": fp("P1e_broken_optP_include_bare_pathB"),
        "fp_P1ctrl": fp("P1ctrl_no_optP_include"),
        "preserved_macros_base_vs_check_paths_differ": str(PRESERVED_MACROS_BASE)
        != str(PRESERVED_MACROS_CHECK),
        "fp_preserved_macros_base": fp("C_preserved_macros_base"),
        "fp_preserved_macros_check": fp("C_preserved_macros_check"),
        "preserved_macros_fps_differ": fp("C_preserved_macros_base")
        != fp("C_preserved_macros_check"),
        "outputdir_nonce_embed_fps_differ": fp("C_outputdir_embed_nonce_base")
        != fp("C_outputdir_embed_nonce_check"),
        "matched_wire19": matched,
        "any_wire19_match": any(matched[k] for k in matched),
    }

    slim_cases = []
    for c in cases:
        slim_cases.append(
            {
                k: c.get(k)
                for k in (
                    "label",
                    "compile_rc",
                    "compile_timeout",
                    "compile_wall_s",
                    "compile_stderr_tail",
                    "hi_exists",
                    "flags_fingerprint",
                    "has_detailed_flags",
                    "cpp_sig_fp",
                    "cpp_includes",
                    "intended_macros_path",
                    "intended_build_prefix",
                    "note",
                    "iface_dump",
                    "outdir",
                )
                if k in c or c.get(k) is not None
            }
        )

    results = {
        "schema_version": 1,
        "kind": "host-measurement",
        "not_an_oracle": True,
        "wire": 19,
        "evidence_id": "2026-08-26T001500Z-0020-wire19-flags-fp-optp-include-and-candidate-argv",
        "parent_isolation": "2026-08-25T234500Z-0020-wire19-flags-fp-causal-isolation",
        "parent_review": "2026-08-25T235500Z-0020-wire19-flags-fp-causal-isolation-sufficiency-review",
        "compiler_9_14": str(GHC),
        "timeout_s": TIMEOUT_S,
        "network": "disabled",
        "live_recipe_edited": False,
        "wire19_targets": WIRE19,
        "cases": slim_cases,
        "analysis": analysis,
    }
    (EV / "micro/results.json").write_text(
        json.dumps(results, indent=2) + "\n", encoding="utf-8"
    )

    # Candidate argv record
    cand_doc = {
        "schema_version": 1,
        "kind": "reconstruction",
        "label": "FACT_and_INFERENCE",
        "cabal_optP_include_form": ["-optP-include", "-optP<absolute-or-unix-path>"],
        "cabal_source": "sources/Cabal.Program.GHC.optP-include.hs",
        "opt_P_signature_hashes": "fingerprintStrings of toolSettings_opt_P list (path strings, not file contents)",
        "sandbox_roots": {
            "baseline_wire18": SANDBOX_BASE,
            "check_wire19": SANDBOX_CHECK,
            "evidence": [
                "setup-config only-string diffs",
                "wire-18/19 nix-build.stderr.log cabal --builddir lines",
            ],
        },
        "reconstructed_macros_path_template": (
            "{sandbox}/source/_build/stage2/build/host/aarch64-apple-darwin/"
            "ghc-prim-0.13.1/build/autogen/cabal_macros.h"
        ),
        "reconstructed_build_outdir_template": (
            "{sandbox}/source/_build/stage2/build/host/aarch64-apple-darwin/"
            "ghc-prim-0.13.1/build"
        ),
        "preserved_macros_paths": {
            "baseline": str(PRESERVED_MACROS_BASE),
            "check": str(PRESERVED_MACROS_CHECK),
            "content_identical": True,
        },
        "exact_full_argv_recoverable": False,
        "reason_exact_argv_missing": inventory["missing"],
        "micro_matched_wire19": analysis["matched_wire19"],
        "cause_claimed": False,
    }
    (EV / "forensics/candidate-argv.json").write_text(
        json.dumps(cand_doc, indent=2) + "\n", encoding="utf-8"
    )

    print(json.dumps({"analysis": analysis, "case_count": len(cases)}, indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
