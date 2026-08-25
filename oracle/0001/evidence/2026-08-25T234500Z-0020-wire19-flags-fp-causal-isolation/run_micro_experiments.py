#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Bounded offline micro-experiments for wire-19 flags-fingerprint isolation.

No live recipe edit. No network. Temp-directory only. Tight timeouts.
Uses preserved matching GHC 9.14 (and optionally 9.8.4) compilers.
"""
from __future__ import annotations

import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[5] if False else Path.cwd()
# When run from repo root:
REPO = Path.cwd()
EV = (
    REPO
    / "oracle/0001/evidence/2026-08-25T234500Z-0020-wire19-flags-fp-causal-isolation"
)
BASE = Path("/nix/store/1jsdhs6s2wzq7ip8j4qc8ka66ahh39vy-ghc-jvm-native-oracle-9.14")
CHECK = Path(
    ".cache/forensics/wire-19/vpfkzw57j6m2diqwrziyjzgwqyn08f0b-ghc-jvm-native-oracle-9.14"
)
GHC914 = BASE / "bin/ghc"
GHC984 = Path("/nix/store/fddf91s2rq2bgwyrg0kp5phv0xhcbqkz-ghc-9.8.4/bin/ghc")
TIMEOUT_S = 60
WIRE19_DUMMY_BASE_FP = "d5aff65cbc0bec99e0c427408e493e15"
WIRE19_DUMMY_CHECK_FP = "ad5e2fcd4a885e8dd6d8f3d6b5661d54"
WIRE19_PRELUDE_BASE_FP = "11e6bb7c86da9fed04626ab302a0245e"
WIRE19_PRELUDE_CHECK_FP = "91ff9e96205421c0e1ca88b0584a1f6e"

FP_RE = re.compile(r"flags:\s*fingerprint:\s*(\S+)")
DETAIL_RE = re.compile(r"(?ms)^Self-Recomp\n(.*?)(?=^\S|\Z)")


def run(cmd: list[str], cwd: Path, env: dict[str, str] | None = None) -> dict:
    t0 = time.time()
    try:
        p = subprocess.run(
            cmd,
            cwd=str(cwd),
            env=env or os.environ.copy(),
            capture_output=True,
            text=True,
            timeout=TIMEOUT_S,
            check=False,
        )
        return {
            "cmd": cmd,
            "cwd": str(cwd),
            "rc": p.returncode,
            "stdout": p.stdout,
            "stderr": p.stderr,
            "wall_s": round(time.time() - t0, 3),
            "timeout": False,
        }
    except subprocess.TimeoutExpired as e:
        return {
            "cmd": cmd,
            "cwd": str(cwd),
            "rc": None,
            "stdout": (e.stdout or b"").decode() if isinstance(e.stdout, bytes) else (e.stdout or ""),
            "stderr": (e.stderr or b"").decode() if isinstance(e.stderr, bytes) else (e.stderr or ""),
            "wall_s": round(time.time() - t0, 3),
            "timeout": True,
        }


def parse_iface(text: str) -> dict:
    m = FP_RE.search(text)
    out: dict = {"flags_fingerprint": m.group(1) if m else None}
    out["has_detailed_flags"] = "no detailed info" not in text and "cpp-options:" in text
    # capture cpp-options block if present
    if "cpp-options:" in text:
        # crude extract of includes lines under cpp-options
        lines = text.splitlines()
        for i, line in enumerate(lines):
            if line.strip() == "cpp-options:" or line.strip().startswith("cpp-options:"):
                block = []
                for j in range(i + 1, min(i + 40, len(lines))):
                    if lines[j] and not lines[j].startswith(" ") and not lines[j].startswith("\t"):
                        if j > i + 1:
                            break
                    block.append(lines[j])
                out["cpp_options_block"] = "\n".join(block)
                break
    return out


def compile_and_show(
    work: Path,
    ghc: Path,
    extra: list[str],
    label: str,
    src_name: str = "Dummy.hs",
    outdir: Path | None = None,
) -> dict:
    # Shared -outputdir is required for equality comparisons: setStubDir adds
    # the stub/output dir into includePaths, which is hashed into flags fp.
    outdir = outdir or (work / "out-shared")
    outdir.mkdir(exist_ok=True)
    # Remove prior artifacts for this module so recompile is forced
    for pat in ("Dummy.hi", "Dummy.o", "Dummy.dyn_hi", "Dummy.dyn_o", "Empty.hi", "Empty.o"):
        p = outdir / pat
        if p.exists():
            p.unlink()
    hi = outdir / ("Empty.hi" if src_name.startswith("Empty") else "Dummy.hi")
    cmd = [
        str(ghc),
        "-O0",
        "-c",
        src_name,
        "-outputdir",
        str(outdir),
        "-fwrite-if-self-recomp-flags",
        *extra,
    ]
    # strip credential-ish env
    env = {
        k: v
        for k, v in os.environ.items()
        if not any(x in k.upper() for x in ("KEY", "TOKEN", "SECRET", "PASSWORD", "CREDENTIAL"))
    }
    env["HOME"] = str(work / "home")
    (work / "home").mkdir(exist_ok=True)
    r = run(cmd, work, env)
    result = {"label": label, "compile": r, "hi_exists": hi.is_file()}
    if hi.is_file():
        show = run([str(ghc), "--show-iface", str(hi)], work, env)
        result["show"] = {
            "rc": show["rc"],
            "wall_s": show["wall_s"],
            "timeout": show["timeout"],
        }
        parsed = parse_iface(show["stdout"])
        result["parsed"] = parsed
        # save iface dump
        dump = EV / "micro" / f"{label}.iface.txt"
        dump.write_text(show["stdout"], encoding="utf-8")
        result["iface_dump"] = str(dump.relative_to(REPO))
    return result


def main() -> int:
    assert GHC914.is_file(), GHC914
    EV.mkdir(parents=True, exist_ok=True)
    (EV / "micro").mkdir(exist_ok=True)
    (EV / "sources").mkdir(exist_ok=True)
    (EV / "forensics").mkdir(exist_ok=True)

    cases: list[dict] = []
    with tempfile.TemporaryDirectory(prefix="w19-flags-fp-") as td:
        work = Path(td)
        # Minimal Dummy matching ghc-prim style module name
        (work / "Dummy.hs").write_text(
            "{-# LANGUAGE NoImplicitPrelude #-}\nmodule Dummy where\n",
            encoding="utf-8",
        )
        # Also Empty for 9.8 if needed
        (work / "Empty.hs").write_text(
            "{-# LANGUAGE NoImplicitPrelude #-}\nmodule Empty where\n",
            encoding="utf-8",
        )

        pkg_db = BASE / "lib/package.conf.d"
        base_extra = [
            "-package-db",
            str(pkg_db),
            "-hide-all-packages",
            "-package",
            "ghc-prim",
            "-this-unit-id",
            "ghc-prim-0.13.1",
        ]

        # A: repeatability
        a1 = compile_and_show(work, GHC914, base_extra, "A1_repeat")
        a2 = compile_and_show(work, GHC914, base_extra, "A2_repeat")
        cases.append(a1)
        cases.append(a2)

        fp_a1 = (a1.get("parsed") or {}).get("flags_fingerprint")
        fp_a2 = (a2.get("parsed") or {}).get("flags_fingerprint")

        # B: sandbox-like -ghcversion-file (E5 class; expect no flags change vs control)
        # Use two different fake paths that exist as files
        gv1 = work / "gv1" / "ghcversion.h"
        gv2 = work / "gv2" / "ghcversion.h"
        gv1.parent.mkdir(parents=True)
        gv2.parent.mkdir(parents=True)
        gv1.write_text("#define __GLASGOW_HASKELL__ 914\n", encoding="utf-8")
        gv2.write_text("#define __GLASGOW_HASKELL__ 914\n", encoding="utf-8")
        b1 = compile_and_show(
            work, GHC914, base_extra + ["-ghcversion-file", str(gv1)], "B1_ghcversion_a"
        )
        b2 = compile_and_show(
            work, GHC914, base_extra + ["-ghcversion-file", str(gv2)], "B2_ghcversion_b"
        )
        cases.extend([b1, b2])

        # C: -optc-ffile-prefix-map (not hashed per E5)
        c1 = compile_and_show(
            work,
            GHC914,
            base_extra
            + ["-optc-ffile-prefix-map=/nix/var/nix/builds/nix-AAA=/build"],
            "C1_prefixmap_a",
        )
        c2 = compile_and_show(
            work,
            GHC914,
            base_extra
            + ["-optc-ffile-prefix-map=/nix/var/nix/builds/nix-BBB=/build"],
            "C2_prefixmap_b",
        )
        cases.extend([c1, c2])

        # D: -i import path (not hashed)
        d1 = compile_and_show(
            work, GHC914, base_extra + ["-i", str(work / "srcA")], "D1_i_a"
        )
        (work / "srcA").mkdir(exist_ok=True)
        (work / "srcB").mkdir(exist_ok=True)
        d1 = compile_and_show(
            work, GHC914, base_extra + ["-i" + str(work / "srcA")], "D1_i_a"
        )
        d2 = compile_and_show(
            work, GHC914, base_extra + ["-i" + str(work / "srcB")], "D2_i_b"
        )
        cases.extend([d1, d2])

        # E: -I include path (HASHED)
        inc_a = work / "incA"
        inc_b = work / "incB"
        inc_a.mkdir(exist_ok=True)
        inc_b.mkdir(exist_ok=True)
        e0 = compile_and_show(work, GHC914, base_extra, "E0_no_I")
        e1 = compile_and_show(
            work, GHC914, base_extra + ["-I" + str(inc_a)], "E1_I_a"
        )
        e2 = compile_and_show(
            work, GHC914, base_extra + ["-I" + str(inc_b)], "E2_I_b"
        )
        cases.extend([e0, e1, e2])

        # F: -optP-include (HASHED via opt_P_signature)
        h_a = work / "macrosA.h"
        h_b = work / "macrosB.h"
        h_a.write_text("/* a */\n", encoding="utf-8")
        h_b.write_text("/* b */\n", encoding="utf-8")
        f1 = compile_and_show(
            work,
            GHC914,
            base_extra + ["-optP-include", str(h_a)],
            "F1_optP_include_a",
        )
        f2 = compile_and_show(
            work,
            GHC914,
            base_extra + ["-optP-include", str(h_b)],
            "F2_optP_include_b",
        )
        cases.extend([f1, f2])

        # G: -optP-D (HASHED)
        g1 = compile_and_show(
            work, GHC914, base_extra + ["-optP-DFOO=1"], "G1_optP_D_a"
        )
        g2 = compile_and_show(
            work, GHC914, base_extra + ["-optP-DFOO=2"], "G2_optP_D_b"
        )
        cases.extend([g1, g2])

        # H: different -outputdir already per-case; compare shared vs note
        # I: -fobject-determinism if supported
        info = run([str(GHC914), "--show-options"], work)
        has_obj_det = "-fobject-determinism" in info["stdout"]
        if has_obj_det:
            i1 = compile_and_show(
                work, GHC914, base_extra + ["-fobject-determinism"], "I1_obj_det"
            )
            i0 = compile_and_show(work, GHC914, base_extra, "I0_no_obj_det")
            cases.extend([i0, i1])

        # J: attempt closer argv — include path from ghc-prim package include
        prim_inc = BASE / "stage2/store/host/aarch64-apple-darwin/lib/ghc-prim-0.13.1/include"
        j1 = compile_and_show(
            work,
            GHC914,
            base_extra + (["-I" + str(prim_inc)] if prim_inc.is_dir() else []),
            "J1_prim_include",
        )
        cases.append(j1)

        # 9.8.4 minimal if available
        if GHC984.is_file():
            k1 = compile_and_show(work, GHC984, [], "K1_984_plain", src_name="Empty.hs")
            # fix: Empty.hs produces Empty.hi
            # re-do carefully
            outdir = work / "out-K1_984_plain"
            if outdir.exists():
                shutil.rmtree(outdir)
            outdir.mkdir()
            r = run(
                [
                    str(GHC984),
                    "-O0",
                    "-c",
                    "Empty.hs",
                    "-outputdir",
                    str(outdir),
                    "-fwrite-if-self-recomp-flags",
                ],
                work,
            )
            hi = outdir / "Empty.hi"
            k = {"label": "K1_984_plain", "compile": r, "hi_exists": hi.is_file()}
            if hi.is_file():
                show = run([str(GHC984), "--show-iface", str(hi)], work)
                k["parsed"] = parse_iface(show["stdout"])
                (EV / "micro" / "K1_984_plain.iface.txt").write_text(
                    show["stdout"], encoding="utf-8"
                )
            cases.append(k)

    # Analysis
    def fp(c: dict) -> str | None:
        return (c.get("parsed") or {}).get("flags_fingerprint")

    analysis = {
        "repeatability_A1_A2_equal": fp(a1) is not None and fp(a1) == fp(a2),
        "fp_A1": fp(a1),
        "fp_A2": fp(a2),
        "ghcversion_B1_B2_equal": fp(b1) == fp(b2),
        "ghcversion_equals_control": fp(b1) == fp(a1),
        "prefixmap_C1_C2_equal": fp(c1) == fp(c2),
        "prefixmap_equals_control": fp(c1) == fp(a1),
        "importPaths_D1_D2_equal": fp(d1) == fp(d2),
        "importPaths_equals_control": fp(d1) == fp(a1),
        "include_E1_E2_differ": fp(e1) != fp(e2),
        "include_E1_differs_from_E0": fp(e1) != fp(e0),
        "optP_include_F1_F2_differ": fp(f1) != fp(f2),
        "optP_D_G1_G2_differ": fp(g1) != fp(g2),
        "matched_wire19_dummy_base": any(
            fp(c) == WIRE19_DUMMY_BASE_FP for c in cases if fp(c)
        ),
        "matched_wire19_dummy_check": any(
            fp(c) == WIRE19_DUMMY_CHECK_FP for c in cases if fp(c)
        ),
        "matched_wire19_prelude_base": any(
            fp(c) == WIRE19_PRELUDE_BASE_FP for c in cases if fp(c)
        ),
        "matched_wire19_prelude_check": any(
            fp(c) == WIRE19_PRELUDE_CHECK_FP for c in cases if fp(c)
        ),
        "has_object_determinism_option": has_obj_det,
    }

    # Strip bulky stdout from compile records for JSON
    slim = []
    for c in cases:
        s = {
            "label": c["label"],
            "hi_exists": c.get("hi_exists"),
            "compile_rc": (c.get("compile") or {}).get("rc"),
            "compile_timeout": (c.get("compile") or {}).get("timeout"),
            "compile_wall_s": (c.get("compile") or {}).get("wall_s"),
            "compile_stderr_tail": ((c.get("compile") or {}).get("stderr") or "")[-500:],
            "flags_fingerprint": fp(c),
            "has_detailed_flags": (c.get("parsed") or {}).get("has_detailed_flags"),
            "iface_dump": c.get("iface_dump"),
        }
        if (c.get("parsed") or {}).get("cpp_options_block"):
            s["cpp_options_block"] = c["parsed"]["cpp_options_block"]
        slim.append(s)

    out = {
        "schema_version": 1,
        "kind": "host-measurement",
        "not_an_oracle": True,
        "wire": 19,
        "hold_parent": "2026-08-25T231000Z-0020-wire19-hold-census-fix-sufficiency-review",
        "compiler_9_14": str(GHC914),
        "compiler_9_8_4": str(GHC984),
        "timeout_s": TIMEOUT_S,
        "network": "disabled",
        "live_recipe_edited": False,
        "wire19_targets": {
            "dummy_base": WIRE19_DUMMY_BASE_FP,
            "dummy_check": WIRE19_DUMMY_CHECK_FP,
            "prelude_base": WIRE19_PRELUDE_BASE_FP,
            "prelude_check": WIRE19_PRELUDE_CHECK_FP,
        },
        "cases": slim,
        "analysis": analysis,
    }
    (EV / "micro" / "results.json").write_text(
        json.dumps(out, indent=2) + "\n", encoding="utf-8"
    )
    print(json.dumps(analysis, indent=2))
    return 0


if __name__ == "__main__":
    # fix boolean for json in dict above - use True
    import pathlib

    # rewrite true -> will fix in file
    sys.exit(main())
