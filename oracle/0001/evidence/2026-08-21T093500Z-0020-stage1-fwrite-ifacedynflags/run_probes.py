#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Stage1 orig vs copy Dummy compile with -fwrite-if-self-recomp-flags.

No native-ghc rebuild. No live-recipe edit. Does not execute COPY/bin/ghc
(stage2 check compiler). Executes each preserved stage1 ghc only.
"""
from __future__ import annotations

import hashlib
import json
import os
import re
import shutil
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[4]
EV = Path(__file__).resolve().parent
ORIG = Path("/nix/store/llniv2pmphq6f86wqhg8iw8z48wl791x-ghc-jvm-native-oracle-9.14")
COPY = ROOT / (
    ".cache/forensics/9zx9g6p3wiz6bbnvzmcbwk20l3idpnf6-ghc-jvm-native-oracle-9.14"
)
S1_REL = "cabal-store/stage1/host/aarch64-apple-darwin/bin/ghc"
READER = ORIG / "bin/ghc"
GHC_SRC = Path("/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source")
PKGDB = ORIG / "lib/package.conf.d"
HEAD = "f4b3cb1e508efd97ddf82c87630c1f693c668a18"

DENY_ENV = re.compile(
    r"(?i)(key|token|secret|password|passwd|credential|cookie|authorization|"
    r"aws|ssh|github|gitlab|openai|anthropic|grok|xai|netrc|pgp|gpg|askpass|"
    r"nix_ssl|cert|private)"
)

IFACE_FIELDS = [
    "main-is",
    "safe-mode",
    "lang",
    "exts",
    "cpp.includes",
    "cpp.opts",
    "cpp.signature",
    "js.includes",
    "js.opts",
    "js.signature",
    "cmm.includes",
    "cmm.opts",
    "cmm.signature",
    "paths",
    "prof",
    "ticky",
    "codegen",
    "fat-iface",
    "debug-level",
    "caller-cc-filters",
]


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as fh:
        for chunk in iter(lambda: fh.read(1 << 16), b""):
            h.update(chunk)
    return h.hexdigest()


def sha256_bytes(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def sha256_text(text: str) -> str:
    return sha256_bytes(text.encode("utf-8"))


def filtered_env() -> dict[str, str]:
    out: dict[str, str] = {}
    for k, v in os.environ.items():
        if DENY_ENV.search(k) or DENY_ENV.search(v):
            continue
        if k in ("GHC_PACKAGE_PATH", "GHC_PACKAGE_PATH_UNSET"):
            continue
        out[k] = v
    out.pop("GHC_PACKAGE_PATH", None)
    return out


def run(
    argv: list[str],
    cwd: Path,
    env: dict[str, str],
    timeout: int = 60,
) -> dict:
    rec: dict = {
        "argv": argv,
        "cwd": str(cwd),
        "argv_sha256": sha256_text("\0".join(argv)),
        "env_sha256": sha256_text(
            "\n".join(f"{k}={env[k]}" for k in sorted(env))
        ),
    }
    try:
        p = subprocess.run(
            argv,
            cwd=cwd,
            env=env,
            capture_output=True,
            timeout=timeout,
        )
        rec.update(
            {
                "rc": p.returncode,
                "stdout": p.stdout.decode("utf-8", "replace"),
                "stderr": p.stderr.decode("utf-8", "replace"),
                "timeout": False,
                "exception": None,
            }
        )
        if p.returncode < 0:
            rec["signal"] = -p.returncode
    except subprocess.TimeoutExpired as e:
        rec.update(
            {
                "rc": None,
                "stdout": (e.stdout or b"").decode("utf-8", "replace")
                if isinstance(e.stdout, (bytes, bytearray))
                else (e.stdout or ""),
                "stderr": (e.stderr or b"").decode("utf-8", "replace")
                if isinstance(e.stderr, (bytes, bytearray))
                else (e.stderr or ""),
                "timeout": True,
                "exception": "TimeoutExpired",
            }
        )
    except Exception as e:
        rec.update(
            {
                "rc": None,
                "stdout": "",
                "stderr": "",
                "timeout": False,
                "exception": f"{type(e).__name__}: {e}",
            }
        )
    rec["stdout_sha256"] = sha256_text(rec.get("stdout") or "")
    rec["stderr_sha256"] = sha256_text(rec.get("stderr") or "")
    return rec


def parse_dynflags(text: str) -> dict:
    """Parse pprIfaceDynFlags block from --show-iface."""
    out: dict = {}
    m = re.search(r"flags:\s*fingerprint:\s*([0-9a-f]{32})", text)
    out["flags_fingerprint"] = m.group(1) if m else None
    m = re.search(r"ABI hash:\s*([0-9a-f]{32})", text)
    out["ABI hash"] = m.group(1) if m else None
    m = re.search(r"interface hash:\s*([0-9a-f]{32})", text)
    out["interface hash"] = m.group(1) if m else None
    m = re.search(r"src hash:\s*([0-9a-f]{32})", text)
    out["src hash"] = m.group(1) if m else None
    out["has_detailed_flags"] = "no detailed info" not in text

    def grab(key: str) -> str | None:
        m = re.search(rf"^\s*{re.escape(key)}:\s*(.*)$", text, re.M)
        return m.group(1).strip() if m else None

    out["main-is"] = grab("main-is")
    out["safe-mode"] = grab("safe-mode")
    out["lang"] = grab("lang")
    out["paths"] = grab("paths")
    out["prof"] = grab("prof")
    out["fat-iface"] = grab("fat-iface")
    out["debug-level"] = grab("debug-level")
    out["caller-cc-filters"] = grab("caller-cc-filters")

    m = re.search(r"exts:\s*\[(.*?)\]", text, re.S)
    out["exts"] = re.sub(r"\s+", " ", m.group(1)).strip() if m else None

    m = re.search(r"ticky:\n(.*?)(?:\n\s+codegen:)", text, re.S)
    out["ticky"] = m.group(1).strip() if m else ""

    m = re.search(r"codegen:\n(.*?)(?:\n\s+fat-iface:)", text, re.S)
    out["codegen"] = re.sub(r"\s+", " ", m.group(1)).strip() if m else None

    def cpp_block(name: str) -> dict:
        m = re.search(
            rf"{name}:\n(.*?)(?:\n\s+(?:js-options:|cmm-options:|paths:))",
            text,
            re.S,
        )
        block = m.group(1) if m else ""
        inc = re.search(r"includes:\n(.*?)(?:\n\s+opts:)", block, re.S)
        opts = re.search(r"opts:\n(.*?)(?:\n\s+signature:)", block, re.S)
        sig = re.search(r"signature:\n\s*(.*)$", block, re.M)
        return {
            "includes": re.sub(r"\s+", " ", inc.group(1)).strip() if inc else "",
            "opts": re.sub(r"\s+", " ", opts.group(1)).strip() if opts else "",
            "signature": sig.group(1).strip() if sig else "",
        }

    cpp = cpp_block("cpp-options")
    js = cpp_block("js-options")
    cmm = cpp_block("cmm-options")
    out["cpp.includes"] = cpp["includes"]
    out["cpp.opts"] = cpp["opts"]
    out["cpp.signature"] = cpp["signature"]
    out["js.includes"] = js["includes"]
    out["js.opts"] = js["opts"]
    out["js.signature"] = js["signature"]
    out["cmm.includes"] = cmm["includes"]
    out["cmm.opts"] = cmm["opts"]
    out["cmm.signature"] = cmm["signature"]
    m = re.search(r"\(([0-9a-f]{32})\)", out["cpp.signature"] or "")
    out["opt_P_fingerprint"] = m.group(1) if m else None
    return out


def compile_common_argv(compiler: str, src: Path, shared: Path) -> list[str]:
    return [
        compiler,
        "-c",
        str(src),
        "-outputdir",
        str(shared),
        "-odir",
        str(shared),
        "-hidir",
        str(shared),
        "-stubdir",
        str(shared),
        "-fwrite-if-self-recomp-flags",
        "-fobject-determinism",
        "-fforce-recomp",
        "-no-user-package-db",
        "-package-db",
        str(PKGDB),
        "-hide-all-packages",
        "-package",
        "ghc-internal",
        "-this-unit-id",
        "probe-dummy-0.1.0.0",
    ]


def main() -> int:
    work = EV / "work"
    if work.exists():
        shutil.rmtree(work)
    srcdir = work / "src"
    shared = work / "shared-out"
    orig_out = EV / "probes" / "orig"
    copy_out = EV / "probes" / "copy"
    for d in (srcdir, shared, orig_out, copy_out, EV / "decoded", EV / "interrupted"):
        d.mkdir(parents=True, exist_ok=True)

    dummy_src = GHC_SRC / "libraries/ghc-bignum/Dummy.hs"
    src = srcdir / "Dummy.hs"
    shutil.copyfile(dummy_src, src)
    empty = srcdir / "Empty.hs"
    empty.write_text(
        "{-# LANGUAGE NoImplicitPrelude #-}\nmodule Empty where\n",
        encoding="utf-8",
    )

    env = filtered_env()
    env["TMPDIR"] = str(work / "tmp")
    (work / "tmp").mkdir(parents=True, exist_ok=True)
    env["HOME"] = str(work / "home")
    (work / "home").mkdir(parents=True, exist_ok=True)

    s1o = str(ORIG / S1_REL)
    s1c = str((COPY / S1_REL).resolve())
    reader = str(READER)

    facts = {
        "live_recipe_edited": False,
        "native_ghc_rebuilt": False,
        "check_stage2_ghc_executed": False,
        "e6_started": False,
        "e7_started": False,
        "oracle_expected_0001": "absent",
        "iface_reader": reader,
        "orig_stage1": s1o,
        "copy_stage1": s1c,
        "orig_stage1_sha256": sha256_file(ORIG / S1_REL),
        "copy_stage1_sha256": sha256_file(COPY / S1_REL),
        "settings_equal": (
            sha256_file(ORIG / "cabal-store/stage1/host/aarch64-apple-darwin/lib/settings")
            == sha256_file(COPY / "cabal-store/stage1/host/aarch64-apple-darwin/lib/settings")
        ),
        "native_ghc_nix_sha256": sha256_file(ROOT / "nix/native-ghc.nix"),
        "wrapper_sha256": sha256_file(ROOT / "nix/cabal-e1-storedir-wrapper.py"),
        "dummy_src_sha256": sha256_file(src),
        "pkgdb": str(PKGDB),
        "shared_out": str(shared),
    }

    identity = []
    for label, exe in (("orig", s1o), ("copy", s1c)):
        rec = run([exe, "--version"], cwd=work, env=env, timeout=20)
        rec2 = run([exe, "--print-libdir"], cwd=work, env=env, timeout=20)
        identity.append({"label": label, "exe": exe, "version": rec, "print_libdir": rec2})
        dest = orig_out if label == "orig" else copy_out
        (dest / "version.txt").write_text(rec.get("stdout") or "", encoding="utf-8")
        (dest / "print-libdir.txt").write_text(rec2.get("stdout") or "", encoding="utf-8")
        (dest / "version.json").write_text(json.dumps(rec, indent=2) + "\n", encoding="utf-8")
        (dest / "print-libdir.json").write_text(json.dumps(rec2, indent=2) + "\n", encoding="utf-8")

    copy_runs = identity[1]["version"]["rc"] == 0
    orig_runs = identity[0]["version"]["rc"] == 0
    facts["orig_stage1_runs"] = orig_runs
    facts["copy_stage1_runs"] = copy_runs

    compiles = []
    if orig_runs and copy_runs:
        for label, exe, dest in (
            ("orig", s1o, orig_out),
            ("copy", s1c, copy_out),
        ):
            if shared.exists():
                shutil.rmtree(shared)
            shared.mkdir(parents=True, exist_ok=True)
            argv = compile_common_argv(exe, Path("Dummy.hs"), shared)
            rec = run(argv, cwd=srcdir, env=env, timeout=90)
            rec["label"] = label
            rec["hi"] = str(shared / "Dummy.hi")
            rec["hi_exists"] = (shared / "Dummy.hi").is_file()
            if rec["hi_exists"]:
                rec["hi_sha256"] = sha256_file(shared / "Dummy.hi")
                rec["hi_bytes"] = (shared / "Dummy.hi").stat().st_size
                shutil.copyfile(shared / "Dummy.hi", dest / "Dummy.hi")
            (dest / "compile.json").write_text(json.dumps(rec, indent=2) + "\n", encoding="utf-8")
            (dest / "compile.stderr.txt").write_text(rec.get("stderr") or "", encoding="utf-8")
            (dest / "compile.stdout.txt").write_text(rec.get("stdout") or "", encoding="utf-8")
            compiles.append(rec)

        # Empty.hs control with identical scheme
        empty_compiles = []
        for label, exe, dest in (
            ("orig", s1o, orig_out),
            ("copy", s1c, copy_out),
        ):
            if shared.exists():
                shutil.rmtree(shared)
            shared.mkdir(parents=True, exist_ok=True)
            argv = compile_common_argv(exe, Path("Empty.hs"), shared)
            argv[argv.index("-this-unit-id") + 1] = "probe-empty-0.1.0.0"
            rec = run(argv, cwd=srcdir, env=env, timeout=90)
            rec["label"] = label
            rec["module"] = "Empty"
            rec["hi_exists"] = (shared / "Empty.hi").is_file()
            if rec["hi_exists"]:
                rec["hi_sha256"] = sha256_file(shared / "Empty.hi")
                shutil.copyfile(shared / "Empty.hi", dest / "Empty.hi")
            (dest / "empty-compile.json").write_text(
                json.dumps(rec, indent=2) + "\n", encoding="utf-8"
            )
            empty_compiles.append(rec)
    else:
        empty_compiles = []

    decoded_pairs = []
    for name in ("Dummy.hi", "Empty.hi"):
        op = orig_out / name
        cp = copy_out / name
        if not (op.is_file() and cp.is_file()):
            continue
        oshow = run([reader, "--show-iface", str(op)], cwd=work, env=env, timeout=30)
        cshow = run([reader, "--show-iface", str(cp)], cwd=work, env=env, timeout=30)
        (orig_out / f"{name}.iface.txt").write_text(oshow.get("stdout") or "", encoding="utf-8")
        (copy_out / f"{name}.iface.txt").write_text(cshow.get("stdout") or "", encoding="utf-8")
        po = parse_dynflags(oshow.get("stdout") or "")
        pc = parse_dynflags(cshow.get("stdout") or "")
        fields = []
        first = None
        for k in IFACE_FIELDS:
            eq = po.get(k) == pc.get(k)
            fields.append({"field": k, "equal": eq, "orig": po.get(k), "copy": pc.get(k)})
            if not eq and first is None:
                first = k
        decoded_pairs.append(
            {
                "module": name,
                "orig_hi_sha256": sha256_file(op),
                "copy_hi_sha256": sha256_file(cp),
                "hi_bytes_equal": op.read_bytes() == cp.read_bytes(),
                "orig_flags": po.get("flags_fingerprint"),
                "copy_flags": pc.get("flags_fingerprint"),
                "flags_equal": po.get("flags_fingerprint") == pc.get("flags_fingerprint"),
                "orig_opt_P_fingerprint": po.get("opt_P_fingerprint"),
                "copy_opt_P_fingerprint": pc.get("opt_P_fingerprint"),
                "opt_P_fingerprint_equal": po.get("opt_P_fingerprint")
                == pc.get("opt_P_fingerprint"),
                "has_detailed_flags_orig": po.get("has_detailed_flags"),
                "has_detailed_flags_copy": pc.get("has_detailed_flags"),
                "orig_abi": po.get("ABI hash"),
                "copy_abi": pc.get("ABI hash"),
                "orig_src": po.get("src hash"),
                "copy_src": pc.get("src hash"),
                "first_differing_ifacedynflags_member": first,
                "all_ifacedynflags_equal": first is None,
                "fields": fields,
            }
        )

    out = {
        "schema_version": 1,
        "kind": "host-measurement",
        "not_an_oracle": True,
        "head": HEAD,
        "facts": facts,
        "identity": identity,
        "compiles": compiles,
        "empty_compiles": empty_compiles,
        "decoded": decoded_pairs,
        "env_keys": sorted(env.keys()),
        "env_sha256": sha256_text("\n".join(f"{k}={env[k]}" for k in sorted(env))),
    }
    (EV / "decoded" / "ifacedynflags-diff.json").write_text(
        json.dumps(out, indent=2) + "\n", encoding="utf-8"
    )
    # Do not catalog work products (.o / tmp). Dumps and .hi copies live in probes/.
    if work.exists():
        shutil.rmtree(work)
    print(
        json.dumps(
            {
                "orig_runs": orig_runs,
                "copy_runs": copy_runs,
                "compiles": [
                    (c["label"], c.get("rc"), c.get("hi_exists"), c.get("signal"))
                    for c in compiles
                ],
                "decoded": [
                    {
                        "module": d["module"],
                        "flags_equal": d["flags_equal"],
                        "opt_P_equal": d["opt_P_fingerprint_equal"],
                        "first": d["first_differing_ifacedynflags_member"],
                        "orig_flags": d["orig_flags"],
                        "copy_flags": d["copy_flags"],
                        "opt_P": d["orig_opt_P_fingerprint"],
                    }
                    for d in decoded_pairs
                ],
            },
            indent=2,
        )
    )
    return 0


if __name__ == "__main__":
    sys.exit(main())
