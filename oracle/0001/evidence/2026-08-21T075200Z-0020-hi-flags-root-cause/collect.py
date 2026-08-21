#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Read-only E5 .hi flags-hash investigation. No native-ghc rebuild. No recipe edit.

Uses known-good llniv2pm/bin/ghc only. Never executes the check compiler.
"""
from __future__ import annotations

import hashlib
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[4]
EV = Path(__file__).resolve().parent
ORIG = Path(
    "/nix/store/llniv2pmphq6f86wqhg8iw8z48wl791x-ghc-jvm-native-oracle-9.14"
)
COPY = ROOT / (
    ".cache/forensics/9zx9g6p3wiz6bbnvzmcbwk20l3idpnf6-ghc-jvm-native-oracle-9.14"
)
GHC = ORIG / "bin/ghc"
WRAP = ORIG / "e4-host-ghc/bin/ghc"
GHC_SRC = Path("/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source")
CABAL_SRC = Path("/nix/store/capwlpxvcr7gn2c19sdwbs56hmjyxw55-source")
PREFIX_ORIG = str(ORIG)
PREFIX_CHECK = (
    "/nix/store/9zx9g6p3wiz6bbnvzmcbwk20l3idpnf6-ghc-jvm-native-oracle-9.14"
)
PLACEHOLDER = "$GHC_ORACLE_OUT"
HEAD = "22b19ab33c043c1305a23b9089b6a91c72bcbe85"

HI_RELS = [
    "cabal-store/stage2/host/aarch64-apple-darwin/lib/ghc-bignum-1.4/Dummy.hi",
    "cabal-store/stage2/host/aarch64-apple-darwin/lib/ghc-prim-0.13.1/Dummy.hi",
    "cabal-store/stage2/host/aarch64-apple-darwin/lib/Cabal-3.17.0.1/Paths_Cabal.hi",
    "cabal-store/stage2/host/aarch64-apple-darwin/lib/Cabal-3.17.0.1/Distribution/Backpack/Id.hi",
    "cabal-store/stage2/host/aarch64-apple-darwin/lib/base-4.22.0.0/Prelude.hi",
]
SETUP_RELS = [
    "stage2/build/host/aarch64-apple-darwin/ghc-bignum-1.4/setup-config",
    "stage2/build/host/aarch64-apple-darwin/ghc-prim-0.13.1/setup-config",
    "stage2/build/host/aarch64-apple-darwin/Cabal-3.17.0.1/setup-config",
    "stage2/build/host/aarch64-apple-darwin/base-4.22.0.0/setup-config",
]
HASH_KEYS = (
    "ABI hash",
    "interface hash",
    "src hash",
    "flags fingerprint",
    "opt hash",
    "hpc hash",
    "plugin hash",
    "orphan hash",
)
DENY_ENV = re.compile(
    r"(?i)(key|token|secret|password|passwd|credential|cookie|authorization|"
    r"aws|ssh|github|gitlab|openai|anthropic|grok|xai|netrc|pgp|gpg|askpass|"
    r"nix_ssl|cert|private)"
)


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


def run(argv: list[str], cwd: Path | None = None, env: dict | None = None, timeout: int = 60) -> subprocess.CompletedProcess:
    return subprocess.run(
        argv,
        cwd=cwd,
        env=env,
        check=False,
        capture_output=True,
        text=True,
        timeout=timeout,
    )


def parse_iface(text: str) -> dict[str, str]:
    out: dict[str, str] = {}
    m = re.search(r"ABI hash:\s*([0-9a-f]{32})", text)
    if m:
        out["ABI hash"] = m.group(1)
    m = re.search(r"interface hash:\s*([0-9a-f]{32})", text)
    if m:
        out["interface hash"] = m.group(1)
    m = re.search(r"src hash:\s*([0-9a-f]{32})", text)
    if m:
        out["src hash"] = m.group(1)
    m = re.search(r"flags:\s*fingerprint:\s*([0-9a-f]{32})", text)
    if m:
        out["flags fingerprint"] = m.group(1)
    m = re.search(r"opt hash:\s*([0-9a-f]{32})", text)
    if m:
        out["opt hash"] = m.group(1)
    m = re.search(r"hpc hash:\s*([0-9a-f]{32})", text)
    if m:
        out["hpc hash"] = m.group(1)
    m = re.search(r"plugin hash:\s*([0-9a-f]{32})", text)
    if m:
        out["plugin hash"] = m.group(1)
    m = re.search(r"orphan hash:\s*([0-9a-f]{32})", text)
    if m:
        out["orphan hash"] = m.group(1)
    out["missing_extra_flag_info"] = (
        "no detailed info, recompile with -fwrite-if-self-recomp-flags" in text
    )
    return out


def norm_prefixes(text: str) -> str:
    return text.replace(PREFIX_ORIG, PLACEHOLDER).replace(PREFIX_CHECK, PLACEHOLDER)


def extract_strings(data: bytes) -> list[str]:
    return [m.group(0) for m in re.finditer(rb"[\x20-\x7e]{8,}", data)]


def copy_excerpt(src: Path, dest: Path, start: int, end: int, note: str) -> None:
    lines = src.read_text(encoding="utf-8", errors="replace").splitlines(True)
    body = "".join(lines[start - 1 : end])
    dest.parent.mkdir(parents=True, exist_ok=True)
    dest.write_text(
        f"-- excerpt {src} lines {start}-{end}\n-- {note}\n{body}",
        encoding="utf-8",
    )


def write_sources() -> None:
    d = EV / "sources"
    copy_excerpt(
        GHC_SRC / "compiler/GHC/Iface/Recomp/Flags.hs",
        d / "GHC.Iface.Recomp.Flags.fingerprintDynFlags.hs",
        36,
        165,
        "fingerprintDynFlags IfaceDynFlags fields; Note [path flags]",
    )
    copy_excerpt(
        GHC_SRC / "compiler/GHC/Iface/Flags.hs",
        d / "GHC.Iface.Flags.IfaceDynFlags.hs",
        26,
        193,
        "IfaceDynFlags Binary/ppr; missingExtraFlagInfo; IfaceCppOptions",
    )
    copy_excerpt(
        GHC_SRC / "compiler/GHC/Iface/Recomp.hs",
        d / "GHC.Iface.Recomp.mkSelfRecomp.hs",
        533,
        1182,
        "checkFlagHash + mkSelfRecomp Opt_WriteSelfRecompFlags",
    )
    copy_excerpt(
        GHC_SRC / "compiler/GHC/Iface/Recomp/Types.hs",
        d / "GHC.Iface.Recomp.Types.IfaceSelfRecomp.hs",
        60,
        127,
        "IfaceSelfRecomp mi_sr_flag_hash FingerprintWithValue",
    )
    copy_excerpt(
        GHC_SRC / "compiler/GHC/Iface/Recomp/Binary.hs",
        d / "GHC.Iface.Recomp.Binary.computeFingerprint.hs",
        1,
        52,
        "computeFingerprint Binary then MD5",
    )
    copy_excerpt(
        GHC_SRC / "compiler/GHC/SysTools/Cpp.hs",
        d / "GHC.SysTools.Cpp.getGhcVersionIncludeFlags.hs",
        175,
        292,
        "pipeline -include PATH; not DynFlags includePaths",
    )
    copy_excerpt(
        GHC_SRC / "compiler/GHC/Driver/IncludeSpecs.hs",
        d / "GHC.Driver.IncludeSpecs.hs",
        1,
        48,
        "flattenIncludes; quote-implicit stripped before fingerprint",
    )
    copy_excerpt(
        GHC_SRC / "compiler/GHC/Driver/Session.hs",
        d / "GHC.Driver.Session.addIncludePath.hs",
        801,
        803,
        "addGhcVersionFile",
    )
    copy_excerpt(
        GHC_SRC / "compiler/GHC/Driver/Session.hs",
        d / "GHC.Driver.Session.opt_P_signature.hs",
        447,
        472,
        "opt_P_signature wayOptP + toolSettings_opt_P_fingerprint",
    )
    copy_excerpt(
        GHC_SRC / "compiler/GHC/Driver/Session.hs",
        d / "GHC.Driver.Session.addIncludePath-picPOpts.hs",
        3343,
        3513,
        "addIncludePath -> includePathsGlobal; picPOpts PIC-only",
    )
    copy_excerpt(
        GHC_SRC / "compiler/GHC/Driver/Flags.hs",
        d / "GHC.Driver.Flags.codeGenFlags.hs",
        967,
        994,
        "codeGenFlags includes Opt_ObjectDeterminism not WriteSelfRecompFlags",
    )
    copy_excerpt(
        GHC_SRC / "compiler/GHC/Driver/Pipeline/Execute.hs",
        d / "GHC.Driver.Pipeline.Execute.collectIncludeDirs.hs",
        307,
        316,
        "package include-dirs are CC/asm -I, not DynFlags",
    )
    copy_excerpt(
        GHC_SRC / "compiler/GHC/Utils/Binary.hs",
        d / "GHC.Utils.Binary.FingerprintWithValue.hs",
        1969,
        1995,
        "Fingerprint stored even when value is Nothing",
    )
    copy_excerpt(
        GHC_SRC / "compiler/GHC/Driver/DynFlags.hs",
        d / "GHC.Driver.DynFlags.ghcVersionFile.hs",
        420,
        425,
        "ghcVersionFile Maybe FilePath",
    )
    copy_excerpt(
        CABAL_SRC / "Cabal/src/Distribution/Simple/Program/GHC.hs",
        d / "Cabal.Program.GHC.renderGhcOptions.hs",
        659,
        980,
        "response files GHC>=9.4; -I ghcOptCppIncludePath; -optP-include",
    )
    copy_excerpt(
        CABAL_SRC / "Cabal/src/Distribution/Simple/GHC/Internal.hs",
        d / "Cabal.GHC.Internal.includePaths.hs",
        342,
        546,
        "always -I autogen+odir; always -optP-include cabal_macros.h",
    )
    copy_excerpt(
        CABAL_SRC / "Cabal/src/Distribution/Simple/BuildPaths.hs",
        d / "Cabal.BuildPaths.autogen.hs",
        156,
        177,
        "autogen under buildDir",
    )
    copy_excerpt(
        CABAL_SRC / "Cabal/src/Distribution/Simple/Program/ResponseFile.hs",
        d / "Cabal.Program.ResponseFile.hs",
        26,
        46,
        "withTempFileEx response file; contents are argv lines",
    )
    (d / "README.md").write_text(
        "# Pinned source excerpts\n\n"
        f"ghc-src `{GHC_SRC}` rev 2c2ebfa8.\n"
        f"cabal-src `{CABAL_SRC}` rev 01d053ac.\n",
        encoding="utf-8",
    )


def collect_setup_config() -> dict:
    out: dict = {"kind": "fact", "packages": []}
    for rel in SETUP_RELS:
        op = ORIG / rel
        cp = COPY / rel
        rec = {
            "rel": rel,
            "orig_exists": op.is_file(),
            "copy_exists": cp.is_file(),
        }
        if op.is_file() and cp.is_file():
            ob = op.read_bytes()
            cb = cp.read_bytes()
            rec.update(
                {
                    "orig_sha256": sha256_file(op),
                    "copy_sha256": sha256_file(cp),
                    "orig_bytes": len(ob),
                    "copy_bytes": len(cb),
                    "orig_nonce_66999": ob.decode("latin1").count("nix-66999-1701424855"),
                    "copy_nonce_33487": cb.decode("latin1").count("nix-33487-3874527161"),
                    "orig_has_9zx9": b"9zx9g6p3" in ob,
                    "copy_has_9zx9": b"9zx9g6p3" in cb,
                    "orig_has_llniv": b"llniv2pm" in ob,
                    "copy_has_llniv": b"llniv2pm" in cb,
                    "orig_ghcversion": _first(re.findall(r"-ghcversion-file=[^\x00-\x1f]+", ob.decode("latin1"))),
                    "copy_ghcversion": _first(re.findall(r"-ghcversion-file=[^\x00-\x1f]+", cb.decode("latin1"))),
                    "orig_filemap": _first(re.findall(r"-optc-ffile-prefix-map=[^\x00-\x1f]+", ob.decode("latin1"))),
                    "copy_filemap": _first(re.findall(r"-optc-ffile-prefix-map=[^\x00-\x1f]+", cb.decode("latin1"))),
                    "orig_compiler_wrap": b"e4-host-ghc/bin/ghc" in ob,
                    "copy_compiler_wrap": b"e4-host-ghc/bin/ghc" in cb,
                }
            )
            ot = ob.decode("latin1").replace("nix-66999-1701424855", "$SANDBOX")
            ct = cb.decode("latin1").replace("nix-33487-3874527161", "$SANDBOX")
            rec["nonce_normalized_equal"] = ot == ct
            rec["literal_dash_I_count_orig"] = len(re.findall(r"(?:^|[\x00\s])-I/", ot))
            rec["sandbox_source_orig"] = _first(
                re.findall(r"/nix/var/nix/builds/nix-66999-1701424855/source[^\x00-\x1f]*", ob.decode("latin1"))
            )
            rec["sandbox_source_copy"] = _first(
                re.findall(r"/nix/var/nix/builds/nix-33487-3874527161/source[^\x00-\x1f]*", cb.decode("latin1"))
            )
            (EV / "setup-config" / (rel.replace("/", "_") + ".orig.strings.txt")).write_text(
                "\n".join(s.decode("ascii", "ignore") for s in extract_strings(ob) if b"nix" in s or b"ghc" in s or b"-I" in s or b"opt" in s)[:],
                encoding="utf-8",
            )
        out["packages"].append(rec)
    (EV / "setup-config" / "comparison.json").write_text(
        json.dumps(out, indent=2) + "\n", encoding="utf-8"
    )
    return out


def _first(xs: list[str]) -> str | None:
    return xs[0] if xs else None


def collect_show_iface() -> dict:
    reader = str(GHC)
    summary = {
        "kind": "fact",
        "iface_reader": reader,
        "check_ghc_executed": False,
        "normalized_prefixes_only": [PREFIX_ORIG, PREFIX_CHECK],
        "placeholder": PLACEHOLDER,
        "not_an_oracle": True,
        "records": [],
    }
    for rel in HI_RELS:
        op = ORIG / rel
        cp = COPY / rel
        name = rel.replace("/", "_")
        o_txt = run([reader, "--show-iface", str(op)], timeout=30).stdout
        c_txt = run([reader, "--show-iface", str(cp)], timeout=30).stdout
        (EV / "show-iface" / "orig" / f"{name}.txt").parent.mkdir(parents=True, exist_ok=True)
        (EV / "show-iface" / "copy" / f"{name}.txt").parent.mkdir(parents=True, exist_ok=True)
        (EV / "show-iface" / "norm-orig" / f"{name}.txt").parent.mkdir(parents=True, exist_ok=True)
        (EV / "show-iface" / "norm-copy" / f"{name}.txt").parent.mkdir(parents=True, exist_ok=True)
        (EV / "show-iface" / "diff-raw").mkdir(parents=True, exist_ok=True)
        (EV / "show-iface" / "diff-norm").mkdir(parents=True, exist_ok=True)
        (EV / "show-iface" / "orig" / f"{name}.txt").write_text(o_txt, encoding="utf-8")
        (EV / "show-iface" / "copy" / f"{name}.txt").write_text(c_txt, encoding="utf-8")
        no = norm_prefixes(o_txt)
        nc = norm_prefixes(c_txt)
        (EV / "show-iface" / "norm-orig" / f"{name}.txt").write_text(no, encoding="utf-8")
        (EV / "show-iface" / "norm-copy" / f"{name}.txt").write_text(nc, encoding="utf-8")
        raw_diff = run(["diff", "-u", str(EV / "show-iface" / "orig" / f"{name}.txt"), str(EV / "show-iface" / "copy" / f"{name}.txt")]).stdout
        norm_diff = run(["diff", "-u", str(EV / "show-iface" / "norm-orig" / f"{name}.txt"), str(EV / "show-iface" / "norm-copy" / f"{name}.txt")]).stdout
        (EV / "show-iface" / "diff-raw" / f"{name}.diff").write_text(raw_diff, encoding="utf-8")
        (EV / "show-iface" / "diff-norm" / f"{name}.diff").write_text(norm_diff, encoding="utf-8")
        oh = parse_iface(o_txt)
        ch = parse_iface(c_txt)
        rec = {
            "file": rel,
            "orig_sha256": sha256_text(o_txt),
            "copy_sha256": sha256_text(c_txt),
            "norm_orig_sha256": sha256_text(no),
            "norm_copy_sha256": sha256_text(nc),
            "raw_diff_sha256": sha256_text(raw_diff),
            "norm_diff_sha256": sha256_text(norm_diff),
            "orig_hi_sha256": sha256_file(op),
            "copy_hi_sha256": sha256_file(cp),
            "orig_hi_bytes": op.stat().st_size,
            "copy_hi_bytes": cp.stat().st_size,
            "raw_equal": o_txt == c_txt,
            "norm_equal": no == nc,
            "contains_output_store_after_norm": PREFIX_ORIG[11:19] in no or PREFIX_CHECK[11:19] in nc,
            "contains_nix_var_builds_raw_orig": "/nix/var/nix/builds" in o_txt,
            "contains_nix_var_builds_raw_copy": "/nix/var/nix/builds" in c_txt,
            "orig_hashes": oh,
            "copy_hashes": ch,
            "hash_keys_equal": {k: oh.get(k) == ch.get(k) for k in HASH_KEYS if k in oh or k in ch},
        }
        summary["records"].append(rec)
    (EV / "show-iface" / "summary.json").write_text(json.dumps(summary, indent=2) + "\n", encoding="utf-8")
    return summary


def filtered_env(env: dict[str, str]) -> dict:
    names = sorted(env)
    values = {}
    denied = []
    for k in names:
        if DENY_ENV.search(k):
            denied.append(k)
            continue
        v = env[k]
        if DENY_ENV.search(v):
            denied.append(k)
            continue
        values[k] = v
    return {"names": names, "values": values, "denied_names": denied}


def compile_probe(name: str, extra: list[str], work: Path, env_extra: dict[str, str] | None = None, src_name: str = "Probe.hs", rsp: list[str] | None = None, outdir: Path | None = None) -> dict:
    outdir = outdir or (work / "shared-out")
    outdir.mkdir(parents=True, exist_ok=True)
    argv = [
        str(GHC),
        "-c",
        str(work / src_name),
        "-outputdir",
        str(outdir),
        "-fforce-recomp",
        "-hidir",
        str(outdir),
        "-odir",
        str(outdir),
    ] + extra
    if rsp is not None:
        rsp_path = outdir / "args.rsp"
        rsp_path.write_text("\n".join(rsp) + "\n", encoding="utf-8")
        argv.append("@" + str(rsp_path))
    env = os.environ.copy()
    if env_extra:
        env.update(env_extra)
    proc = run(argv, cwd=work, env=env, timeout=90)
    hi = outdir / "Probe.hi"
    if src_name != "Probe.hs":
        hi = outdir / (Path(src_name).stem + ".hi")
    dump = ""
    parsed: dict = {}
    if proc.returncode == 0 and hi.is_file():
        dump = run([str(GHC), "--show-iface", str(hi)], timeout=30).stdout
        parsed = parse_iface(dump)
        (EV / "probes" / f"{name}.iface.txt").write_text(dump, encoding="utf-8")
    rec = {
        "name": name,
        "argv": argv,
        "returncode": proc.returncode,
        "stderr_tail": proc.stderr[-2000:],
        "stdout_tail": proc.stdout[-500:],
        "hashes": parsed,
        "flags": parsed.get("flags fingerprint"),
        "abi": parsed.get("ABI hash"),
        "iface": parsed.get("interface hash"),
        "src": parsed.get("src hash"),
        "hi_bytes": hi.stat().st_size if hi.is_file() else None,
        "env_extra_keys": sorted((env_extra or {}).keys()),
    }
    return rec


def collect_probes() -> dict:
    work = Path(tempfile.mkdtemp(prefix="hi-flags-probes-"))
    (work / "Probe.hs").write_text("module Probe where\nx :: Int\nx = 1\n", encoding="utf-8")
    inc_a = work / "inc-a"
    inc_b = work / "inc-b"
    inc_a.mkdir()
    inc_b.mkdir()
    gvh = ORIG / "lib/aarch64-apple-darwin/rts-1.0.3/include/ghcversion.h"
    shutil.copyfile(gvh, inc_a / "ghcversion.h")
    shutil.copyfile(gvh, inc_b / "ghcversion.h")
    shutil.copyfile(gvh, work / "ghcversion.h")
    (inc_a / "cabal_macros.h").write_text("/* probe a */\n", encoding="utf-8")
    (inc_b / "cabal_macros.h").write_text("/* probe b */\n", encoding="utf-8")
    (inc_a / "empty.h").write_text("", encoding="utf-8")
    (inc_b / "empty.h").write_text("", encoding="utf-8")
    tmp_a = work / "tmp-a"
    tmp_b = work / "tmp-b"
    tmp_a.mkdir()
    tmp_b.mkdir()
    src_a = work / "src-a"
    src_b = work / "src-b"
    src_a.mkdir()
    src_b.mkdir()
    shared = work / "shared-out"
    out_a = work / "out-a"
    out_b = work / "out-b"

    cases: list[dict] = []

    def add(name: str, extra: list[str], **kw) -> dict:
        kw.setdefault("outdir", shared)
        rec = compile_probe(name, extra, work, **kw)
        cases.append(rec)
        return rec

    add("baseline_1", [])
    add("baseline_2", [])
    add("include_a", [f"-I{inc_a}"])
    add("include_b", [f"-I{inc_b}"])
    add("include_a_repeat", [f"-I{inc_a}"])
    add("optP_include_a", ["-optP-include", f"-optP{inc_a / 'cabal_macros.h'}"])
    add("optP_include_b", ["-optP-include", f"-optP{inc_b / 'cabal_macros.h'}"])
    add("optP_D_a", ["-optP-DPROBE_A=1"])
    add("optP_D_b", ["-optP-DPROBE_B=1"])
    add("e6_ghcversion_a", [f"-ghcversion-file={inc_a / 'ghcversion.h'}"])
    add("e6_ghcversion_b", [f"-ghcversion-file={inc_b / 'ghcversion.h'}"])
    add("e6_ghcversion_rel_cwd", ["-ghcversion-file=ghcversion.h"])
    add("e6_ghcversion_absent", [])
    add("e7_no_uuid", ["-optl-Wl,-no_uuid"])
    add("e7_absent", [])
    add("optc_filemap_a", [f"-optc-ffile-prefix-map={inc_a}=/build"])
    add("optc_filemap_b", [f"-optc-ffile-prefix-map={inc_b}=/build"])
    add("this_unit_a", ["-this-unit-id", "probe-a"])
    add("this_unit_b", ["-this-unit-id", "probe-b"])
    add("import_a", [f"-i{src_a}"])
    add("import_b", [f"-i{src_b}"])
    add("outputdir_a", [], outdir=out_a)
    add("outputdir_b", [], outdir=out_b)
    add("object_determinism_on", ["-fobject-determinism"])
    add("object_determinism_off", ["-fno-object-determinism"])
    add("fwrite_on", ["-fwrite-if-self-recomp-flags"])
    add("fwrite_on_include_a", ["-fwrite-if-self-recomp-flags", f"-I{inc_a}"])
    add("fwrite_e6_a", ["-fwrite-if-self-recomp-flags", f"-ghcversion-file={inc_a / 'ghcversion.h'}"])
    add("fwrite_e6_b", ["-fwrite-if-self-recomp-flags", f"-ghcversion-file={inc_b / 'ghcversion.h'}"])
    add("fwrite_e7", ["-fwrite-if-self-recomp-flags", "-optl-Wl,-no_uuid"])
    add("fwrite_filemap_a", ["-fwrite-if-self-recomp-flags", f"-optc-ffile-prefix-map={inc_a}=/build"])
    add("j1", ["-j1"])
    add("j8", ["-j8"])
    add("tmpdir_a", [], env_extra={"TMPDIR": str(tmp_a)})
    add("tmpdir_b", [], env_extra={"TMPDIR": str(tmp_b)})
    add("rsp_include_a", [], rsp=[f"-I{inc_a}"])
    add("rsp_include_b", [], rsp=[f"-I{inc_b}"])
    add("rsp_same_as_include_a", [], rsp=[f"-I{inc_a}"])

    # verbose argv capture (one compile)
    vdir = work / "verbose"
    vdir.mkdir()
    venv = os.environ.copy()
    vproc = run(
        [str(GHC), "-v2", "-c", str(work / "Probe.hs"), "-outputdir", str(vdir), "-fforce-recomp", f"-I{inc_a}"],
        cwd=work,
        env=venv,
        timeout=90,
    )
    vtext = (vproc.stdout + "\n" + vproc.stderr)[:120000]
    (EV / "probes" / "verbose-v2.txt").write_text(vtext, encoding="utf-8")
    (EV / "probes" / "env-filtered.json").write_text(
        json.dumps(filtered_env(venv), indent=2) + "\n", encoding="utf-8"
    )

    flags = {c["name"]: c.get("flags") for c in cases}

    def changed(a: str, b: str) -> bool | None:
        fa, fb = flags.get(a), flags.get(b)
        if not fa or not fb:
            return None
        return fa != fb

    analysis = {
        "ghc_alone_deterministic_baseline": flags.get("baseline_1") == flags.get("baseline_2") and flags.get("baseline_1") is not None,
        "minus_I_changes_flags": changed("include_a", "include_b"),
        "minus_I_repeat_stable": flags.get("include_a") == flags.get("include_a_repeat"),
        "optP_include_path_changes_flags": changed("optP_include_a", "optP_include_b"),
        "optP_D_changes_flags": changed("optP_D_a", "optP_D_b"),
        "e6_ghcversion_path_changes_flags": changed("e6_ghcversion_a", "e6_ghcversion_b"),
        "e6_vs_absent_changes_flags": changed("e6_ghcversion_a", "baseline_1"),
        "e6_relative_vs_abs_changes_flags": changed("e6_ghcversion_rel_cwd", "e6_ghcversion_a"),
        "e7_no_uuid_changes_flags": changed("e7_no_uuid", "baseline_1"),
        "optc_filemap_changes_flags": changed("optc_filemap_a", "optc_filemap_b"),
        "this_unit_id_changes_flags": changed("this_unit_a", "this_unit_b"),
        "import_paths_minus_i_changes_flags": changed("import_a", "import_b"),
        "object_determinism_changes_flags": changed("object_determinism_on", "object_determinism_off"),
        "fwrite_changes_flags": changed("fwrite_on", "baseline_1"),
        "j_changes_flags": changed("j1", "j8"),
        "tmpdir_changes_flags": changed("tmpdir_a", "tmpdir_b"),
        "outputdir_changes_flags": changed("outputdir_a", "outputdir_b"),
        "outputdir_vs_shared_changes_flags": flags.get("outputdir_a") != flags.get("baseline_1") if flags.get("outputdir_a") and flags.get("baseline_1") else None,
        "rsp_minus_I_changes_flags": changed("rsp_include_a", "rsp_include_b"),
        "rsp_equals_direct_minus_I": flags.get("rsp_include_a") == flags.get("include_a"),
        "fwrite_e6_a_vs_fwrite_on": changed("fwrite_e6_a", "fwrite_on"),
        "fwrite_e7_vs_fwrite_on": changed("fwrite_e7", "fwrite_on"),
        "fwrite_filemap_vs_fwrite_on": changed("fwrite_filemap_a", "fwrite_on"),
        "matched_e5_dummy_orig_flags": flags.get("baseline_1") == "ece2d2f56492f156d06e4a8e108035e6",
        "matched_e5_dummy_copy_flags": flags.get("baseline_1") == "0b1083573f3812c364dabd0eca24fd5f",
        "e5_dummy_orig_flags": "ece2d2f56492f156d06e4a8e108035e6",
        "e5_dummy_copy_flags": "0b1083573f3812c364dabd0eca24fd5f",
    }
    e6_can_close_every_hi = bool(analysis["e6_ghcversion_path_changes_flags"])
    e7_can_close_every_hi = bool(analysis["e7_no_uuid_changes_flags"])
    result = {
        "kind": "host-measurement",
        "not_an_oracle": True,
        "compiler": str(GHC),
        "wrap_not_used_for_probes": str(WRAP),
        "work": str(work),
        "cases": cases,
        "analysis": analysis,
        "e6_can_change_flags_hash": e6_can_close_every_hi,
        "e7_can_change_flags_hash": e7_can_close_every_hi,
        "e6_falsified_for_every_hi_flags": not e6_can_close_every_hi,
        "e7_falsified_for_every_hi_flags": not e7_can_close_every_hi,
    }
    (EV / "probes" / "results.json").write_text(json.dumps(result, indent=2) + "\n", encoding="utf-8")
    return result


def main() -> int:
    assert GHC.is_file(), GHC
    assert COPY.is_dir(), COPY
    assert ORIG.is_dir(), ORIG
    ver = run([str(GHC), "--version"])
    write_sources()
    setup = collect_setup_config()
    iface = collect_show_iface()
    probes = collect_probes()
    meas = {
        "schema_version": 1,
        "kind": "host-measurement",
        "not_an_oracle": True,
        "recorded_at_utc": "2026-08-21T07:52:00Z",
        "head": HEAD,
        "experiment": "hi-flags-root-cause",
        "facts": {
            "drv": "/nix/store/0qpldaycnz8x9lych91rhbvlp35gwppw-ghc-jvm-native-oracle-9.14.drv",
            "iface_reader": str(GHC),
            "check_ghc_executed": False,
            "hi_files_not_mutated": True,
            "live_recipe_edited": False,
            "native_ghc_rebuilt": False,
            "oracle_expected_0001": "absent",
            "ghc_version": ver.stdout.strip(),
            "native_ghc_nix_sha256": sha256_file(ROOT / "nix/native-ghc.nix"),
            "wrapper_sha256": sha256_file(ROOT / "nix/cabal-e1-storedir-wrapper.py"),
        },
        "setup_config": setup,
        "show_iface": {
            "n": len(iface["records"]),
            "all_norm_equal": all(r["norm_equal"] for r in iface["records"]),
        },
        "probes_analysis": probes["analysis"],
        "e6_falsified_for_every_hi_flags": probes["e6_falsified_for_every_hi_flags"],
        "e7_falsified_for_every_hi_flags": probes["e7_falsified_for_every_hi_flags"],
    }
    (EV / "measurements.json").write_text(json.dumps(meas, indent=2) + "\n", encoding="utf-8")
    print(json.dumps({"ok": True, "analysis": probes["analysis"], "e6_falsified": probes["e6_falsified_for_every_hi_flags"], "e7_falsified": probes["e7_falsified_for_every_hi_flags"]}, indent=2))
    return 0


if __name__ == "__main__":
    sys.exit(main())
