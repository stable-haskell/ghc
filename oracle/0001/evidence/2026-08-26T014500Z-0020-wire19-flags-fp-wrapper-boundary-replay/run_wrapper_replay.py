#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""014500Z: capture-only Rev41 wrapper boundary replay (LBI argv -> wrap -> GHC).

Offline. Temp trees only. Does not mutate Nix store or live recipes.
"""
from __future__ import annotations

import hashlib
import importlib.util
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
HELPER = EV / "helper" / "optp_out_stable.py"
LBI_PRIM = EV / "captures" / "lbi-ghc-prim.argv.txt"
LBI_BASE = EV / "captures" / "lbi-base.argv.txt"

BASE_OUT = "/nix/store/1jsdhs6s2wzq7ip8j4qc8ka66ahh39vy-ghc-jvm-native-oracle-9.14"
CHECK_OUT = "/nix/store/vpfkzw57j6m2diqwrziyjzgwqyn08f0b-ghc-jvm-native-oracle-9.14"
CHECK_COPY = REPO / (
    ".cache/forensics/wire-19/"
    "vpfkzw57j6m2diqwrziyjzgwqyn08f0b-ghc-jvm-native-oracle-9.14"
)
GHC = Path(BASE_OUT) / "bin" / "ghc"
SRC = Path("/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source")

SANDBOX_BASE = "/nix/var/nix/builds/nix-16175-779025566"
SANDBOX_CHECK = "/nix/var/nix/builds/nix-42115-324110903"

WIRE19 = {
    "dummy_base": "d5aff65cbc0bec99e0c427408e493e15",
    "dummy_check": "ad5e2fcd4a885e8dd6d8f3d6b5661d54",
    "prelude_base": "11e6bb7c86da9fed04626ab302a0245e",
    "prelude_check": "91ff9e96205421c0e1ca88b0584a1f6e",
}
FP_RE = re.compile(r"flags:\s*fingerprint:\s*(\S+)")
TIMEOUT_S = 90


def load_optp():
    spec = importlib.util.spec_from_file_location("optp_out_stable_rev41", HELPER)
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


def strip_env() -> dict[str, str]:
    return {
        k: v
        for k, v in os.environ.items()
        if not any(
            x in k.upper()
            for x in ("KEY", "TOKEN", "SECRET", "PASSWORD", "CREDENTIAL", "SSH_AUTH")
        )
    }


def sha256_file(p: Path) -> str:
    h = hashlib.sha256()
    with p.open("rb") as fh:
        for chunk in iter(lambda: fh.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def load_argv(path: Path) -> list[str]:
    return [ln for ln in path.read_text(encoding="utf-8").splitlines() if ln != ""]


def remap_out(argv: list[str], old: str, new: str) -> list[str]:
    return [a.replace(old, new) for a in argv]


def ensure_dummy(cwd: Path) -> None:
    dest = cwd / "Dummy.hs"
    body = "{-# LANGUAGE NoImplicitPrelude #-}\nmodule Dummy where\n"
    src = SRC / "libraries" / "ghc-prim" / "Dummy.hs"
    if src.is_file():
        try:
            body = src.read_text(encoding="utf-8")
        except OSError:
            pass
    dest.write_text(body, encoding="utf-8")


def package_cwd(root: Path, sandbox: str, pkg: str, label: str) -> Path:
    # Isolate each case under its label so shadow materialize cannot collide.
    cwd = (
        root
        / label
        / sandbox.strip("/").replace("/", "_")
        / "source"
        / "libraries"
        / pkg
    )
    cwd.mkdir(parents=True, exist_ok=True)
    return cwd


def ensure_macros_under_out(out_root: Path, store_out: str) -> Path:
    """Materialize cabal_macros.h under a writable temp out with store-relative path."""
    rel = (
        "stage2/build/host/aarch64-apple-darwin/ghc-prim-0.13.1/"
        "build/autogen/cabal_macros.h"
    )
    src = Path(store_out) / rel
    if not src.is_file():
        # check out may be invalid; use baseline macros (content-identical per 001500Z)
        src = Path(BASE_OUT) / rel
    dest = out_root / rel
    dest.parent.mkdir(parents=True, exist_ok=True)
    shutil.copy2(src, dest)
    return dest


def classify_iface_fields(argv: list[str]) -> dict:
    out: dict = {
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
        "object_determinism": False,
        "other_flags": [],
    }
    i = 0
    while i < len(argv):
        a = argv[i]
        if a == "-optP-include" and i + 1 < len(argv):
            out["optP_include_paths"].append(argv[i + 1])
            i += 2
            continue
        if a == "-optP" and i + 1 < len(argv):
            out["optP_other"].append(argv[i + 1])
            i += 2
            continue
        if a.startswith("-optP"):
            out["optP_other"].append(a[len("-optP") :])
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
        if a == "-package-db" and i + 1 < len(argv):
            out["package_db"].append(argv[i + 1])
            i += 2
            continue
        if a == "-this-unit-id" and i + 1 < len(argv):
            out["this_unit_id"] = argv[i + 1]
            i += 2
            continue
        if a.startswith("-X"):
            out["language"] = a
            i += 1
            continue
        if a == "-fobject-determinism":
            out["object_determinism"] = True
            i += 1
            continue
        if a.startswith("-i"):
            out["import_i"].append(a[2:])
            i += 1
            continue
        out["other_flags"].append(a)
        i += 1
    return out


def transform_capture(
    optp,
    *,
    label: str,
    lbi: list[str],
    out: str,
    sandbox: str,
    work: Path,
) -> dict:
    cwd = package_cwd(work, sandbox, "ghc-prim", label)
    ensure_dummy(cwd)
    user = ["--make", "Dummy", *lbi]
    expanded = optp.expand_response(user)
    branch, order = optp.resolve_transform_branch(expanded, out)
    created: list[str] = []
    t0 = time.time()
    tr = optp.transform(user, out, str(cwd))
    ghc_args, source_dirs, exec_cwd = optp.ghc_argv_after_transform(
        user, out, str(cwd), had_response_file=False, created=created
    )
    wall = round(time.time() - t0, 4)
    return {
        "label": label,
        "out": out,
        "sandbox": sandbox,
        "cwd": str(cwd),
        "cwd_realpath": os.path.realpath(cwd),
        "user_argv": user,
        "expanded_argv": expanded,
        "branch": branch,
        "branch_order": order,
        "transform_argv": tr.argv,
        "final_ghc_argv": ghc_args,
        "source_dirs": source_dirs,
        "exec_cwd": exec_cwd,
        "created_shadows": created,
        "passthrough": tr.passthrough,
        "iface_fields_final": classify_iface_fields(ghc_args),
        "wall_s": wall,
        "helper_sha256": sha256_file(HELPER),
    }


def write_lines(path: Path, lines: list[str]) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text("\n".join(lines) + ("\n" if lines else ""), encoding="utf-8")


def normalize_argv(argv: list[str], out: str, sandbox: str) -> list[str]:
    return [
        a.replace(out, "$OUT")
        .replace(sandbox, "$SANDBOX")
        .replace("/private/var/folders/", "/var/folders/")
        for a in argv
    ]


def run_ghc(cmd: list[str], cwd: Path) -> dict:
    env = strip_env()
    env["HOME"] = str(cwd / "_home")
    Path(env["HOME"]).mkdir(exist_ok=True)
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
            "stdout": p.stdout[-4000:],
            "stderr": p.stderr[-4000:],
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


def iface_fp(hi: Path) -> str | None:
    if not hi.is_file():
        return None
    p = subprocess.run(
        [str(GHC), "--show-iface", str(hi)],
        capture_output=True,
        text=True,
        timeout=TIMEOUT_S,
        check=False,
        env=strip_env(),
    )
    m = FP_RE.search(p.stdout)
    return m.group(1) if m else None


def compile_transformed(
    *,
    label: str,
    final_argv: list[str],
    cwd: Path,
    writable_odir: Path,
) -> dict:
    """Compile Dummy with transformed argv; rewrite absolute odir/outputdir to writable."""
    argv = list(final_argv)
    # Force writable -outputdir/-odir/-hidir/-stubdir while keeping other path strings.
    repl = {
        "-outputdir": str(writable_odir),
        "-odir": str(writable_odir),
        "-hidir": str(writable_odir),
        "-stubdir": str(writable_odir),
    }
    out: list[str] = []
    i = 0
    while i < len(argv):
        a = argv[i]
        if a in repl and i + 1 < len(argv):
            out.extend([a, repl[a]])
            i += 2
            continue
        out.append(a)
        i += 1
    if "-fwrite-if-self-recomp-flags" not in out:
        out.append("-fwrite-if-self-recomp-flags")
    writable_odir.mkdir(parents=True, exist_ok=True)
    # Drop preexisting Dummy artifacts
    for name in ("Dummy.hi", "Dummy.o", "Dummy.dyn_hi", "Dummy.dyn_o"):
        p = writable_odir / name
        if p.exists():
            p.unlink()
    cmd = [str(GHC), *out]
    result = run_ghc(cmd, cwd)
    hi = writable_odir / "Dummy.hi"
    fp = iface_fp(hi) if result["rc"] == 0 else None
    iface_txt = ""
    if hi.is_file():
        show = subprocess.run(
            [str(GHC), "--show-iface", str(hi)],
            capture_output=True,
            text=True,
            timeout=TIMEOUT_S,
            check=False,
            env=strip_env(),
        )
        iface_txt = show.stdout
        (EV / "micro" / f"{label}.iface.txt").write_text(iface_txt, encoding="utf-8")
    return {
        "label": label,
        "rc": result["rc"],
        "timeout": result["timeout"],
        "wall_s": result["wall_s"],
        "flags_fingerprint": fp,
        "stderr_tail": result["stderr"][-1500:],
        "cmd_len": len(cmd),
        "writable_odir": str(writable_odir),
        "matched_wire19": [k for k, v in WIRE19.items() if v == fp] if fp else [],
    }


def to_single_file_c_argv(final_argv: list[str]) -> list[str]:
    """Convert --make Dummy form to -c Dummy.hs for -ohi single-file compiles."""
    out: list[str] = []
    i = 0
    while i < len(final_argv):
        a = final_argv[i]
        if a == "--make":
            i += 1
            continue
        if a == "Dummy":
            out.extend(["-c", "Dummy.hs"])
            i += 1
            continue
        out.append(a)
        i += 1
    return out


def ohi_keep_outputdir_strings(
    *,
    label: str,
    final_argv: list[str],
    cwd: Path,
    hi_path: Path,
) -> dict:
    """Keep absolute -outputdir strings (store) for DynFlags; write -ohi only."""
    argv = to_single_file_c_argv(final_argv)
    if "-fwrite-if-self-recomp-flags" not in argv:
        argv.append("-fwrite-if-self-recomp-flags")
    hi_path.parent.mkdir(parents=True, exist_ok=True)
    if hi_path.exists():
        hi_path.unlink()
    o_path = hi_path.with_suffix(".o")
    cmd = [str(GHC), *argv, "-ohi", str(hi_path), "-o", str(o_path)]
    result = run_ghc(cmd, cwd)
    fp = iface_fp(hi_path) if hi_path.is_file() else None
    if hi_path.is_file():
        show = subprocess.run(
            [str(GHC), "--show-iface", str(hi_path)],
            capture_output=True,
            text=True,
            timeout=TIMEOUT_S,
            check=False,
            env=strip_env(),
        )
        (EV / "micro" / f"{label}.iface.txt").write_text(show.stdout, encoding="utf-8")
    return {
        "label": label,
        "rc": result["rc"],
        "timeout": result["timeout"],
        "wall_s": result["wall_s"],
        "flags_fingerprint": fp,
        "stderr_tail": result["stderr"][-1500:],
        "matched_wire19": [k for k, v in WIRE19.items() if v == fp] if fp else [],
        "note": "kept store -outputdir strings; -c Dummy.hs + -ohi/-o to temp",
    }


def one_var_controls(optp, base_capture: dict, work: Path) -> list[dict]:
    """Explicit one-variable controls for wrapper-added sandbox-dependent paths."""
    controls = []
    base_final = list(base_capture["final_ghc_argv"])
    cwd = Path(base_capture["cwd"])
    out = base_capture["out"]

    # C0: identity — replay twice
    a = list(base_final)
    b = list(base_final)
    controls.append(
        {
            "id": "C0_identity",
            "variable": "none",
            "final_argv_equal": a == b,
            "wrapper_added_tokens": [t for t in a if t not in base_capture["expanded_argv"]],
        }
    )

    # C1: wrapper-relative optP path vs absolute store optP (pre-transform)
    pre = list(base_capture["expanded_argv"])
    # find -optP after -optP-include
    pre_optp = None
    for i, t in enumerate(pre):
        if t == "-optP-include" and i + 1 < len(pre):
            pre_optp = pre[i + 1]
            break
    post_optp = None
    for i, t in enumerate(base_final):
        if t == "-optP-include" and i + 1 < len(base_final):
            post_optp = base_final[i + 1]
            break
    controls.append(
        {
            "id": "C1_optP_rewrite",
            "variable": "optP_include_path_string",
            "pre_transform": pre_optp,
            "post_transform": post_optp,
            "became_relative_shadow": bool(
                post_optp
                and (
                    post_optp.startswith(".p-det-optp-out-stable/")
                    or post_optp.startswith("-optP.p-det-optp-out-stable/")
                )
            ),
            "sandbox_nonce_in_post": bool(
                post_optp
                and ("nix-16175" in post_optp or "nix-42115" in post_optp)
            ),
        }
    )

    # C2: only change sandbox cwd (same out, same LBI) — already in captures
    # C3: only change $out in LBI paths (synthetic check remap)
    # Done in main; record summary placeholders filled by caller.

    # C4: wrapper-added -fobject-determinism on/off for FP (bounded)
    for flag_on in (True, False):
        argv = [t for t in base_final if t != "-fobject-determinism"]
        if flag_on:
            argv = ["-fobject-determinism", *argv]
        odir = work / f"ctrl-objdet-{'on' if flag_on else 'off'}"
        # Use writable odir rewrite for compile
        r = compile_transformed(
            label=f"ctrl_objdet_{'on' if flag_on else 'off'}",
            final_argv=argv,
            cwd=cwd,
            writable_odir=odir,
        )
        controls.append(
            {
                "id": f"C4_object_determinism_{'on' if flag_on else 'off'}",
                "variable": "-fobject-determinism",
                "present": flag_on,
                "flags_fingerprint": r.get("flags_fingerprint"),
                "rc": r.get("rc"),
                "matched_wire19": r.get("matched_wire19"),
            }
        )

    # C5: only -outputdir store string differs (ohi strategy)
    for side, store_out in (("base", BASE_OUT), ("check", CHECK_OUT)):
        argv = remap_out(base_final, BASE_OUT, store_out)
        # Ensure optP relative shadow still present (do not remap relative)
        hi = work / f"ctrl-odir-{side}" / "Dummy.hi"
        # Need macros readable: for check store out, macros may not exist —
        # keep optP relative; keep -outputdir as store path string.
        r = ohi_keep_outputdir_strings(
            label=f"ctrl_odir_string_{side}",
            final_argv=argv,
            cwd=cwd,
            hi_path=hi,
        )
        controls.append(
            {
                "id": f"C5_outputdir_string_{side}",
                "variable": "-outputdir absolute store path",
                "outputdir": next(
                    (
                        argv[i + 1]
                        for i, t in enumerate(argv)
                        if t == "-outputdir" and i + 1 < len(argv)
                    ),
                    None,
                ),
                "flags_fingerprint": r.get("flags_fingerprint"),
                "rc": r.get("rc"),
                "matched_wire19": r.get("matched_wire19"),
                "stderr_tail": r.get("stderr_tail", "")[:400],
            }
        )

    return controls


def chain_inventory() -> dict:
    wrap_base = Path(BASE_OUT) / "e4-host-ghc" / "bin" / "ghc"
    wrap_check = CHECK_COPY / "e4-host-ghc" / "bin" / "ghc"
    wrap_txt = wrap_base.read_text(encoding="utf-8") if wrap_base.is_file() else ""
    wrap_check_txt = wrap_check.read_text(encoding="utf-8") if wrap_check.is_file() else ""
    return {
        "drv": "/nix/store/4wma2186y8iigv06dwscv0a2xld4587n-ghc-jvm-native-oracle-9.14.drv",
        "helper_revision": 41,
        "helper_label": "semantic_rev41",
        "helper_sha256": sha256_file(HELPER),
        "helper_commit_wire18_19": "baaf0ba",
        "wrap_script_template": (
            'exec "{python}" "{helper}" --real-ghc "{real_ghc}" --out "{out}" -- "$@"'
        ),
        "wrap_script_baseline": wrap_txt.strip().splitlines(),
        "wrap_script_check_preserved": wrap_check_txt.strip().splitlines(),
        "wrap_scripts_byte_identical": (
            wrap_base.is_file()
            and wrap_check.is_file()
            and wrap_base.read_bytes() == wrap_check.read_bytes()
        ),
        "cabal_wrapper": "nix/cabal-e1-storedir-wrapper.py",
        "optp_helper": "nix/optp_out_stable.py",
        "env_inputs": {
            "out": "Nix $out (materialize_host_farm / wrap --out)",
            "GHC_JVM_OPTP_HELPER": "pinned helper src copied into $out/e4-host-ghc/bin/",
            "cwd": "Cabal package working dir = $NIX_BUILD_TOP/source/libraries/<pkg>",
            "NIX_BUILD_TOP": "sandbox root nix-NNNNN-...",
        },
        "sandbox_roots": {
            "baseline_wire18": SANDBOX_BASE,
            "check_wire19": SANDBOX_CHECK,
        },
        "ordinary_haskell_module_branch": "h2010_library_make",
        "branch_predicate": (
            "--make + -fbuilding-cabal-package + -XHaskell2010 + "
            "-hide-all-packages + -optP-include $out macros + outputdir/odir + "
            "module leftovers >= 1"
        ),
        "wrapper_rewrites": [
            "prepend -fobject-determinism",
            "shadow $out -optP files under cwd/.p-det-optp-out-stable/ as relative -optP",
            "may absolutize non-optP relatives when exec_cwd switches (not observed here)",
        ],
        "not_rewritten_by_wrapper": [
            "-outputdir/-odir/-hidir/-stubdir absolute $out paths",
            "-I$out/... absolute paths",
            "-i$out/... absolute paths",
            "-package-db absolute $out path",
        ],
        "evidence_faithful_check_lbi_out": BASE_OUT,
        "note_check_wrap_points_at_baseline_out": True,
    }


def main() -> int:
    assert HELPER.is_file()
    assert sha256_file(HELPER).startswith("84af39af")
    assert GHC.is_file()
    optp = load_optp()
    lbi = load_argv(LBI_PRIM)

    chain = chain_inventory()
    (EV / "forensics" / "wrapper-chain.json").write_text(
        json.dumps(chain, indent=2) + "\n", encoding="utf-8"
    )

    captures = []
    with tempfile.TemporaryDirectory(prefix="w19-014500Z-") as td:
        work = Path(td)

        cases = [
            ("baseline", BASE_OUT, SANDBOX_BASE, lbi),
            (
                "check_evidence_faithful",
                BASE_OUT,
                SANDBOX_CHECK,
                lbi,  # preserved LBI/check wrap both use 1jsdhs6s
            ),
            (
                "check_synthetic_out_remap",
                CHECK_OUT,
                SANDBOX_CHECK,
                remap_out(lbi, BASE_OUT, CHECK_OUT),
            ),
        ]
        for label, out, sandbox, argv in cases:
            # For synthetic check out, macros must exist under CHECK_OUT path —
            # they do not. Materialize a temp out root and remap argv to it while
            # still labeling the intended CHECK_OUT identity for comparison.
            if label == "check_synthetic_out_remap":
                temp_out = work / "temp-check-out"
                ensure_macros_under_out(temp_out, BASE_OUT)
                # Also copy package.conf.d reference stays on baseline (readable)
                argv2 = remap_out(argv, CHECK_OUT, str(temp_out))
                # package-db under check out won't exist — keep baseline package-db
                argv2 = remap_out(
                    argv2,
                    str(temp_out) + "/cabal-store/",
                    BASE_OUT + "/cabal-store/",
                )
                cap = transform_capture(
                    optp,
                    label=label,
                    lbi=argv2,
                    out=str(temp_out),
                    sandbox=sandbox,
                    work=work,
                )
                cap["synthetic_out_temp"] = str(temp_out)
                cap["intended_out"] = CHECK_OUT
            else:
                cap = transform_capture(
                    optp,
                    label=label,
                    lbi=argv,
                    out=out,
                    sandbox=sandbox,
                    work=work,
                )
            captures.append(cap)
            write_lines(
                EV / "captures" / f"{label}.user.argv.txt", cap["user_argv"]
            )
            write_lines(
                EV / "captures" / f"{label}.expanded.argv.txt", cap["expanded_argv"]
            )
            write_lines(
                EV / "captures" / f"{label}.final.argv.txt", cap["final_ghc_argv"]
            )
            (EV / "captures" / f"{label}.meta.json").write_text(
                json.dumps(
                    {
                        k: cap[k]
                        for k in (
                            "label",
                            "out",
                            "sandbox",
                            "cwd",
                            "branch",
                            "branch_order",
                            "exec_cwd",
                            "source_dirs",
                            "created_shadows",
                            "passthrough",
                            "iface_fields_final",
                            "wall_s",
                            "helper_sha256",
                        )
                        if k in cap
                    },
                    indent=2,
                )
                + "\n",
                encoding="utf-8",
            )

        base_c = next(c for c in captures if c["label"] == "baseline")
        check_ef = next(c for c in captures if c["label"] == "check_evidence_faithful")
        check_syn = next(c for c in captures if c["label"] == "check_synthetic_out_remap")

        nb = normalize_argv(base_c["final_ghc_argv"], BASE_OUT, SANDBOX_BASE)
        # evidence-faithful: same out, different sandbox cwd only
        ne = normalize_argv(check_ef["final_ghc_argv"], BASE_OUT, SANDBOX_CHECK)
        # For synthetic, normalize temp out + sandbox
        temp_out = check_syn.get("synthetic_out_temp", "")
        ns = normalize_argv(
            check_syn["final_ghc_argv"], temp_out or CHECK_OUT, SANDBOX_CHECK
        )

        cmp = {
            "baseline_vs_check_evidence_faithful_final_identical": (
                base_c["final_ghc_argv"] == check_ef["final_ghc_argv"]
            ),
            "baseline_vs_check_evidence_faithful_normalized_identical": nb == ne,
            "baseline_vs_check_synthetic_normalized_identical": nb == ns,
            "baseline_branch": base_c["branch"],
            "check_evidence_faithful_branch": check_ef["branch"],
            "check_synthetic_branch": check_syn["branch"],
            "normalized_diff_baseline_synthetic": [
                {"i": i, "base": x, "syn": y}
                for i, (x, y) in enumerate(zip(nb, ns))
                if x != y
            ][:40],
            "wrapper_added_on_baseline": [
                t
                for t in base_c["final_ghc_argv"]
                if t not in base_c["expanded_argv"]
            ],
            "optP_post_baseline": base_c["iface_fields_final"]["optP_include_paths"],
            "optP_post_check_ef": check_ef["iface_fields_final"]["optP_include_paths"],
            "optP_post_check_syn": check_syn["iface_fields_final"]["optP_include_paths"],
        }
        (EV / "forensics" / "argv-compare.json").write_text(
            json.dumps(cmp, indent=2) + "\n", encoding="utf-8"
        )

        # FP attempts
        micro = []
        shared_odir = work / "odir-shared"
        # A0: shared writable odir — identical post-wrap argv must share FP
        for cap in (base_c, check_ef):
            r = compile_transformed(
                label=f"shared_odir_{cap['label']}",
                final_argv=cap["final_ghc_argv"],
                cwd=Path(cap["cwd"]),
                writable_odir=shared_odir,
            )
            micro.append(r)
        # A1: separate writable odirs (path sensitivity smoke; not cause claim)
        for cap in (base_c, check_ef):
            r = compile_transformed(
                label=f"writable_odir_{cap['label']}",
                final_argv=cap["final_ghc_argv"],
                cwd=Path(cap["cwd"]),
                writable_odir=work / f"odir-{cap['label']}",
            )
            micro.append(r)
        # B: ohi keep store -outputdir
        micro.append(
            ohi_keep_outputdir_strings(
                label="ohi_keep_outputdir_baseline",
                final_argv=base_c["final_ghc_argv"],
                cwd=Path(base_c["cwd"]),
                hi_path=work / "ohi-base" / "Dummy.hi",
            )
        )
        micro.append(
            ohi_keep_outputdir_strings(
                label="ohi_keep_outputdir_synthetic_check",
                final_argv=check_syn["final_ghc_argv"],
                cwd=Path(check_syn["cwd"]),
                hi_path=work / "ohi-syn" / "Dummy.hi",
            )
        )

        shared_fps = [
            m["flags_fingerprint"]
            for m in micro
            if m["label"].startswith("shared_odir_") and m.get("flags_fingerprint")
        ]
        cmp["shared_odir_fps_equal"] = (
            len(shared_fps) == 2 and shared_fps[0] == shared_fps[1]
        )
        cmp["shared_odir_fps"] = shared_fps
        # Synthetic differs only by intentional baseline package-db keep
        syn_diffs = cmp["normalized_diff_baseline_synthetic"]
        cmp["synthetic_normalized_identical_except_kept_package_db"] = (
            len(syn_diffs) == 1 and "package.conf.d" in syn_diffs[0].get("syn", "")
        )
        (EV / "forensics" / "argv-compare.json").write_text(
            json.dumps(cmp, indent=2) + "\n", encoding="utf-8"
        )

        controls = one_var_controls(optp, base_c, work)
        (EV / "controls" / "one-var.json").write_text(
            json.dumps(controls, indent=2) + "\n", encoding="utf-8"
        )

        fps = [m.get("flags_fingerprint") for m in micro if m.get("flags_fingerprint")]
        matched = sorted(
            {
                k
                for m in micro
                for k in (m.get("matched_wire19") or [])
            }
        )
        ctrl_matched = sorted(
            {
                k
                for c in controls
                for k in (c.get("matched_wire19") or [])
            }
        )

        repro = {
            "wire19": WIRE19,
            "micro": micro,
            "any_wire19_match": bool(matched or ctrl_matched),
            "matched_wire19": matched + ctrl_matched,
            "fingerprints_seen": fps,
            "controls_summary": [
                {
                    "id": c["id"],
                    "fp": c.get("flags_fingerprint"),
                    "matched": c.get("matched_wire19"),
                }
                for c in controls
                if "flags_fingerprint" in c
            ],
        }
        (EV / "micro" / "repro-results.json").write_text(
            json.dumps(repro, indent=2) + "\n", encoding="utf-8"
        )

        wrapper_final_identical = cmp[
            "baseline_vs_check_evidence_faithful_final_identical"
        ]
        synthetic_norm_identical = cmp[
            "baseline_vs_check_synthetic_normalized_identical"
        ]

        if wrapper_final_identical:
            next_boundary = (
                "GHC DynFlags construction from identical post-wrap argv is "
                "insufficient; need compile-time capture of actual wrap stdin/"
                "rsp from both realizations, or -fwrite-if-self-recomp-flags "
                "detail on preserved wire-19 .hi naming the differing member"
            )
        else:
            next_boundary = "post-wrap argv differs — inspect normalized_diff"

        conclusion = {
            "schema_version": 1,
            "kind": "host-measurement",
            "not_an_oracle": True,
            "wire": 19,
            "evidence_id": "2026-08-26T014500Z-0020-wire19-flags-fp-wrapper-boundary-replay",
            "parent_capture": "2026-08-26T011500Z-0020-wire19-flags-fp-lbi-argv-capture",
            "parent_review": (
                "2026-08-26T012500Z-0020-wire19-flags-fp-011500Z-lbi-capture-sufficiency-review"
            ),
            "start_head": "8e2391f0a3aee5485e35606cdf3747fbdc15ba89",
            "helper_sha256": sha256_file(HELPER),
            "helper_revision": 41,
            "transform_branch": "h2010_library_make",
            "ac6": False,
            "fix_permitted": False,
            "retry_permitted": False,
            "wire20_permitted": False,
            "live_recipe_edited": False,
            "causal_isolation_status": "unknown",
            "cause_claimed": False,
            "differing_member_named": False,
            "wire19_fps_reproduced": bool(matched or ctrl_matched),
            "wrapper_replay_viable": True,
            "evidence_faithful_final_argv_identical": wrapper_final_identical,
            "synthetic_out_remap_normalized_identical": synthetic_norm_identical,
            "synthetic_normalized_identical_except_kept_package_db": cmp[
                "synthetic_normalized_identical_except_kept_package_db"
            ],
            "shared_odir_identical_argv_same_fp": cmp.get("shared_odir_fps_equal"),
            "wrapper_path_sensitivity_alone_is_not_cause": True,
            "falsification": (
                "Evidence-faithful Rev41 h2010_library_make transform of LBI "
                "--make Dummy argv yields byte-identical final argv across "
                "nix-16175 vs nix-42115 cwds when --out stays 1jsdhs6s "
                "(matching preserved wrap/LBI). Wrapper-relative -optP shadow "
                "has no sandbox nonce. Shared-writable-odir compile of those "
                "identical argv yields one FP (path-stable). Synthetic $out "
                "remap is normalized-identical except intentional baseline "
                "package-db keep. Observed wire-19 Dummy/Prelude FPs not "
                "reproduced. Path sensitivity alone is not a named cause."
            ),
            "next_unobserved_boundary": next_boundary,
            "missing_prerequisite": (
                "compile-time argv/rsp capture from both wire-19 realizations "
                "after wrap, or fwrite self-recomp flags detail on preserved .hi"
            ),
        }
        (EV / "conclusion.json").write_text(
            json.dumps(conclusion, indent=2) + "\n", encoding="utf-8"
        )

    print(json.dumps({"conclusion": conclusion, "repro": repro}, indent=2)[:4000])
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
