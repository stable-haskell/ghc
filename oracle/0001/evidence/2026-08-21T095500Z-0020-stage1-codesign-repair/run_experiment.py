#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Forensic enablement: identify SIGKILL victim, ad-hoc re-sign a DUPLICATE only.

Does not modify the preserved E5 copy tree. Does not edit the live recipe.
Does not execute COPY/bin/ghc (stage2). Does not nix-build.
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
DUP_ROOT = ROOT / ".cache/forensics/dup-stage1-resign-9zx9g6p3"
S1_REL = Path("cabal-store/stage1/host/aarch64-apple-darwin")
READER = ORIG / "bin/ghc"
GHC_SRC = Path("/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source")
PKGDB = ORIG / "lib/package.conf.d"
HEAD = "d35e58a8df40fa0a678f0abe6feacb89c722de20"
IPS = Path.home() / "Library/Logs/DiagnosticReports/ghc-2026-08-21-183805.ips"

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
STAGE1_BINS = [
    "ghc",
    "unlit",
    "ghc-pkg",
    "hsc2hs",
    "deriveConstants",
    "genapply",
    "genprimopcode",
    "ghc-toolchain-bin",
]


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as fh:
        for chunk in iter(lambda: fh.read(1 << 16), b""):
            h.update(chunk)
    return h.hexdigest()


def sha256_text(text: str) -> str:
    return hashlib.sha256(text.encode("utf-8")).hexdigest()


def filtered_env() -> dict[str, str]:
    out: dict[str, str] = {}
    for k, v in os.environ.items():
        if DENY_ENV.search(k) or DENY_ENV.search(v):
            continue
        out[k] = v
    out.pop("GHC_PACKAGE_PATH", None)
    return out


def run(argv: list[str], cwd: Path | None = None, env: dict | None = None, timeout: int = 60) -> dict:
    rec: dict = {
        "argv": argv,
        "cwd": str(cwd) if cwd else None,
        "argv_sha256": sha256_text("\0".join(argv)),
    }
    try:
        p = subprocess.run(
            argv, cwd=cwd, env=env, capture_output=True, timeout=timeout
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
                else "",
                "stderr": (e.stderr or b"").decode("utf-8", "replace")
                if isinstance(e.stderr, (bytes, bytearray))
                else "",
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


def codesign_verify(path: Path) -> dict:
    p = subprocess.run(
        ["codesign", "--verify", "--verbose=4", str(path)],
        capture_output=True,
        timeout=30,
    )
    err = p.stderr.decode("utf-8", "replace")
    return {
        "path": str(path),
        "rc": p.returncode,
        "valid": p.returncode == 0,
        "stderr": err.strip(),
        "invalid_signature": "invalid signature" in err.lower(),
    }


def codesign_display(path: Path) -> str:
    p = subprocess.run(
        ["codesign", "-d", "--verbose=4", str(path)],
        capture_output=True,
        timeout=30,
    )
    return (p.stderr.decode("utf-8", "replace") + p.stdout.decode("utf-8", "replace"))


def parse_dynflags(text: str) -> dict:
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

    for k in (
        "main-is",
        "safe-mode",
        "lang",
        "paths",
        "prof",
        "fat-iface",
        "debug-level",
        "caller-cc-filters",
    ):
        out[k] = grab(k)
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

    for prefix, name in (("cpp", "cpp-options"), ("js", "js-options"), ("cmm", "cmm-options")):
        b = cpp_block(name)
        out[f"{prefix}.includes"] = b["includes"]
        out[f"{prefix}.opts"] = b["opts"]
        out[f"{prefix}.signature"] = b["signature"]
    m = re.search(r"\(([0-9a-f]{32})\)", out.get("cpp.signature") or "")
    out["opt_P_fingerprint"] = m.group(1) if m else None
    return out


def compile_argv(compiler: str, src_name: str, shared: Path, unit: str) -> list[str]:
    return [
        compiler,
        "-c",
        src_name,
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
        unit,
    ]


def extract_ips(path: Path) -> dict:
    text = path.read_text(encoding="utf-8", errors="replace")
    i = text.find("\n{")
    body = json.loads(text[i + 1 :])
    t0 = (body.get("threads") or [{}])[0]
    frames = t0.get("frames") or []
    img0 = (body.get("usedImages") or [{}])[0]
    return {
        "source_ips": str(path),
        "procName": body.get("procName"),
        "procPath": body.get("procPath"),
        "parentProc": body.get("parentProc"),
        "pid": body.get("pid"),
        "parentPid": body.get("parentPid"),
        "captureTime": body.get("captureTime"),
        "exception": body.get("exception"),
        "termination": body.get("termination"),
        "codeSigningID": body.get("codeSigningID"),
        "usedImages0_path": img0.get("path"),
        "usedImages0_name": img0.get("name"),
        "fault_frame0": frames[0] if frames else None,
        "vmRegionInfo": body.get("vmRegionInfo"),
        "note": "Personal identifiers (crashReporterKey, full thread dumps) omitted.",
    }


def main() -> int:
    for d in (
        EV / "inspect",
        EV / "duplicate",
        EV / "probes/orig",
        EV / "probes/repaired-copy",
        EV / "decoded",
    ):
        d.mkdir(parents=True, exist_ok=True)

    orig_ghc = ORIG / S1_REL / "bin/ghc"
    copy_ghc = COPY / S1_REL / "bin/ghc"
    preserved_before = sha256_file(copy_ghc)

    inspect = {
        "kind": "host-measurement",
        "not_an_oracle": True,
        "original_copy_ghc": str(copy_ghc),
        "original_copy_ghc_sha256_before": preserved_before,
        "orig_ghc_sha256": sha256_file(orig_ghc),
        "orig_copy_tree_not_modified_this_slice": True,
        "bins": {},
    }
    for name in STAGE1_BINS:
        op = ORIG / S1_REL / "bin" / name
        cp = COPY / S1_REL / "bin" / name
        inspect["bins"][name] = {
            "orig": codesign_verify(op),
            "copy": codesign_verify(cp),
            "orig_sha256": sha256_file(op),
            "copy_sha256": sha256_file(cp),
            "bytes_equal": op.read_bytes() == cp.read_bytes()
            if op.is_file() and cp.is_file()
            else False,
        }
    inspect["copy_ghc_display"] = codesign_display(copy_ghc)
    inspect["orig_ghc_display"] = codesign_display(orig_ghc)
    inspect["xattr_copy_ghc"] = (
        subprocess.run(["xattr", str(copy_ghc)], capture_output=True, text=True).stdout
    )
    if IPS.is_file():
        inspect["ips"] = extract_ips(IPS)
        (EV / "inspect" / "ips-extract.json").write_text(
            json.dumps(inspect["ips"], indent=2) + "\n", encoding="utf-8"
        )
    (EV / "inspect" / "codesign.json").write_text(
        json.dumps(inspect, indent=2) + "\n", encoding="utf-8"
    )

    killed = inspect.get("ips") or {}
    signing_kill = (
        killed.get("termination", {}).get("namespace") == "CODESIGNING"
        and "Code Signature Invalid" in str(killed.get("exception", {}))
        and killed.get("procName") == "ghc"
        and inspect["bins"]["ghc"]["copy"]["invalid_signature"]
    )
    (EV / "inspect" / "killed-process.json").write_text(
        json.dumps(
            {
                "killed_executable": "copy stage1 ghc",
                "procName": killed.get("procName"),
                "parentProc": killed.get("parentProc"),
                "exception_signal": (killed.get("exception") or {}).get("signal"),
                "termination": killed.get("termination"),
                "signing_kill": signing_kill,
                "unlit_copy_valid": inspect["bins"]["unlit"]["copy"]["valid"],
                "decision": (
                    "Ad-hoc re-sign duplicate ghc only. unlit already verifies. "
                    "Do not modify preserved copy tree."
                    if signing_kill
                    else "STOP: not a verified signing kill."
                ),
            },
            indent=2,
        )
        + "\n",
        encoding="utf-8",
    )
    if not signing_kill:
        print(json.dumps({"signing_kill": False, "stop": True}))
        return 0

    src_tree = COPY / S1_REL
    dup_tree = DUP_ROOT / S1_REL
    if DUP_ROOT.exists():
        shutil.rmtree(DUP_ROOT)
    dup_tree.parent.mkdir(parents=True, exist_ok=True)
    subprocess.run(["cp", "-a", str(src_tree), str(dup_tree)], check=True)
    preserved_after_dup = sha256_file(copy_ghc)
    dup_ghc = dup_tree / "bin/ghc"
    if not dup_ghc.is_file():
        found = list(DUP_ROOT.rglob("bin/ghc"))
        raise SystemExit(f"dup ghc missing; found {found[:8]}")

    dup_before = sha256_file(dup_ghc)
    subprocess.run(["chmod", "-R", "u+w", str(DUP_ROOT)], check=True)
    resign = run(
        ["codesign", "--force", "--sign", "-", str(dup_ghc)],
        cwd=ROOT,
        timeout=120,
    )
    (EV / "duplicate" / "codesign-force-sign.json").write_text(
        json.dumps(resign, indent=2) + "\n", encoding="utf-8"
    )
    dup_after = sha256_file(dup_ghc)
    verify_after = codesign_verify(dup_ghc)
    preserved_after_resign = sha256_file(copy_ghc)
    dup_rec = {
        "dup_root": str(DUP_ROOT),
        "dup_ghc": str(dup_ghc),
        "original_copy_sha256_before": preserved_before,
        "original_copy_sha256_after_dup": preserved_after_dup,
        "original_copy_sha256_after_resign": preserved_after_resign,
        "original_copy_unchanged": preserved_before
        == preserved_after_dup
        == preserved_after_resign,
        "dup_sha256_before_resign": dup_before,
        "dup_sha256_after_resign": dup_after,
        "dup_bytes_changed_by_resign": dup_before != dup_after,
        "verify_after": verify_after,
        "resign_command": ["codesign", "--force", "--sign", "-", str(dup_ghc)],
        "required_macho_resigned": ["ghc"],
        "not_resigned": [b for b in STAGE1_BINS if b != "ghc"],
        "note": "unlit already valid; Dummy -c does not exec ghc-pkg/hsc2hs.",
    }
    (EV / "duplicate" / "hashes.json").write_text(
        json.dumps(dup_rec, indent=2) + "\n", encoding="utf-8"
    )

    # Probes
    work = EV / "work"
    if work.exists():
        shutil.rmtree(work)
    srcdir = work / "src"
    shared = work / "shared-out"
    srcdir.mkdir(parents=True)
    shutil.copyfile(GHC_SRC / "libraries/ghc-bignum/Dummy.hs", srcdir / "Dummy.hs")
    (srcdir / "Empty.hs").write_text(
        "{-# LANGUAGE NoImplicitPrelude #-}\nmodule Empty where\n", encoding="utf-8"
    )
    env = filtered_env()
    env["TMPDIR"] = str(work / "tmp")
    env["HOME"] = str(work / "home")
    (work / "tmp").mkdir()
    (work / "home").mkdir()

    s1o = str(orig_ghc)
    s1r = str(dup_ghc.resolve())
    env_sha = sha256_text("\n".join(f"{k}={env[k]}" for k in sorted(env)))
    compiles = []
    for label, exe, dest, unit_mod in (
        ("orig", s1o, EV / "probes/orig", "Dummy"),
        ("repaired-copy", s1r, EV / "probes/repaired-copy", "Dummy"),
        ("orig", s1o, EV / "probes/orig", "Empty"),
        ("repaired-copy", s1r, EV / "probes/repaired-copy", "Empty"),
    ):
        if shared.exists():
            shutil.rmtree(shared)
        shared.mkdir()
        src_name = f"{unit_mod}.hs"
        unit = f"probe-{unit_mod.lower()}-0.1.0.0"
        argv = compile_argv(exe, src_name, shared, unit)
        rec = run(argv, cwd=srcdir, env=env, timeout=90)
        rec["label"] = label
        rec["module"] = unit_mod
        rec["env_sha256"] = env_sha
        hi = shared / f"{unit_mod}.hi"
        rec["hi_exists"] = hi.is_file()
        if rec["hi_exists"]:
            rec["hi_sha256"] = sha256_file(hi)
            rec["hi_bytes"] = hi.stat().st_size
            shutil.copyfile(hi, dest / f"{unit_mod}.hi")
        (dest / f"{unit_mod}-compile.json").write_text(
            json.dumps(rec, indent=2) + "\n", encoding="utf-8"
        )
        (dest / f"{unit_mod}-compile.stderr.txt").write_text(
            rec.get("stderr") or "", encoding="utf-8"
        )
        compiles.append(rec)

    decoded = []
    reader = str(READER)
    for name in ("Dummy.hi", "Empty.hi"):
        op = EV / "probes/orig" / name
        cp = EV / "probes/repaired-copy" / name
        if not (op.is_file() and cp.is_file()):
            decoded.append({"module": name, "missing": True})
            continue
        oshow = run([reader, "--show-iface", str(op)], cwd=work, env=env, timeout=30)
        cshow = run([reader, "--show-iface", str(cp)], cwd=work, env=env, timeout=30)
        (EV / "probes/orig" / f"{name}.iface.txt").write_text(
            oshow.get("stdout") or "", encoding="utf-8"
        )
        (EV / "probes/repaired-copy" / f"{name}.iface.txt").write_text(
            cshow.get("stdout") or "", encoding="utf-8"
        )
        po = parse_dynflags(oshow.get("stdout") or "")
        pc = parse_dynflags(cshow.get("stdout") or "")
        fields = []
        first = None
        for k in IFACE_FIELDS:
            eq = po.get(k) == pc.get(k)
            fields.append({"field": k, "equal": eq, "orig": po.get(k), "copy": pc.get(k)})
            if not eq and first is None:
                first = k
        decoded.append(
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
        "signing_kill": True,
        "re_sign_is_forensic_enablement_not_recipe": True,
        "check_stage2_ghc_executed": False,
        "live_recipe_edited": False,
        "original_copy_unchanged": dup_rec["original_copy_unchanged"],
        "compiles": [
            {
                "label": c["label"],
                "module": c["module"],
                "rc": c.get("rc"),
                "signal": c.get("signal"),
                "hi_exists": c.get("hi_exists"),
            }
            for c in compiles
        ],
        "decoded": decoded,
        "env_sha256": env_sha,
    }
    (EV / "decoded" / "ifacedynflags-diff.json").write_text(
        json.dumps(out, indent=2) + "\n", encoding="utf-8"
    )
    if work.exists():
        shutil.rmtree(work)
    print(
        json.dumps(
            {
                "original_copy_unchanged": dup_rec["original_copy_unchanged"],
                "verify_after": verify_after["valid"],
                "compiles": out["compiles"],
                "decoded": [
                    {
                        "module": d.get("module"),
                        "flags_equal": d.get("flags_equal"),
                        "opt_P_equal": d.get("opt_P_fingerprint_equal"),
                        "first": d.get("first_differing_ifacedynflags_member"),
                        "orig_flags": d.get("orig_flags"),
                        "copy_flags": d.get("copy_flags"),
                    }
                    for d in decoded
                ],
            },
            indent=2,
        )
    )
    return 0


if __name__ == "__main__":
    sys.exit(main())
