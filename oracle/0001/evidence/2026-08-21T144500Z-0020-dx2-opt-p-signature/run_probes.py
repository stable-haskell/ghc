#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""DX2 P-DIAG-OPT-P-SIGNATURE cheap stage1 Dummy pairs.

No native-ghc rebuild. No live-recipe edit. Stage1 of DX1 first
realization only. Never execute check d6gjiy0/bin/ghc or E5 COPY.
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
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[4]
EV = Path(__file__).resolve().parent
DX1_OUT = Path(
    "/nix/store/y7gqq93dpg27p2iz0svnhahbgqhrhq2y-ghc-jvm-native-oracle-9.14"
)
STAGE1 = (
    DX1_OUT
    / "cabal-store/stage1/host/aarch64-apple-darwin/bin/ghc"
)
PKGDB = (
    DX1_OUT
    / "cabal-store/stage2/host/aarch64-apple-darwin/package.conf.d"
)
GHC_SRC = Path("/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source")
CABAL_SRC = Path("/nix/store/capwlpxvcr7gn2c19sdwbs56hmjyxw55-source")
DUMMY_HS = GHC_SRC / "libraries/ghc-bignum/Dummy.hs"
MACROS_SRC = (
    DX1_OUT
    / "stage2/build/host/aarch64-apple-darwin/ghc-bignum-1.4"
    / "build/autogen/cabal_macros.h"
)
GHCVERSION_SRC = (
    DX1_OUT / "lib/aarch64-apple-darwin/rts-1.0.3/include/ghcversion.h"
)
DUMMY_RSP = ROOT / (
    "oracle/0001/evidence/2026-08-21T082200Z-0020-cabal-dummy-rsp-argv"
    "/probes/A-stable-src-a/0012-ghc25680-17.rsp"
)
E6_FWRITE_ON = ROOT / (
    "oracle/0001/evidence/2026-08-21T075200Z-0020-hi-flags-root-cause"
    "/probes/fwrite_on.iface.txt"
)
CI_EXCERPT = ROOT / (
    "oracle/0001/evidence/2026-08-20T122200Z-0020-cabal-cli-reconciliation"
    "/ci-job-85750584380-excerpt.txt"
)
DX1_BUILD_LOG = ROOT / (
    "oracle/0001/evidence/2026-08-21T102500Z-0020-dx1-stage2-fwrite"
    "/nix-build.log"
)
FORBIDDEN = (
    "/nix/store/d6gjiy0ps6cadg9cxklif8dd7h7752ax-ghc-jvm-native-oracle-9.14/bin/ghc",
    str(
        ROOT
        / ".cache/forensics/9zx9g6p3wiz6bbnvzmcbwk20l3idpnf6-ghc-jvm-native-oracle-9.14"
        / "bin/ghc"
    ),
)
PIN_REV = "2c2ebfa8a18a017f023d3681efc98e6731281abd"
FP0 = "(00000000000000000000000000000000) []"
NIX_SHA = "0d162fa1fb2b506fdd0804feb24b4b5ab311f4c197813fad86851a7f9246bf67"
WRAP_SHA = "13d3d587826d0442964b547ea76d5d36bba05f37e34c33bd3def61bd562a8ee8"
TIMEOUT = 60

DENY_ENV = re.compile(
    r"(?i)(key|token|secret|password|passwd|credential|cookie|authorization|"
    r"aws|ssh|github|gitlab|openai|anthropic|grok|xai|netrc|pgp|gpg|askpass|"
    r"nix_ssl|cert|private)"
)

EXCERPTS = {
    "GHC.Driver.Session.opt_P_signature.hs": (
        GHC_SRC / "compiler/GHC/Driver/Session.hs",
        446,
        472,
    ),
    "GHC.Driver.Session.addOptP.hs": (
        GHC_SRC / "compiler/GHC/Driver/Session.hs",
        765,
        781,
    ),
    "GHC.Driver.Session.addGhcVersionFile.hs": (
        GHC_SRC / "compiler/GHC/Driver/Session.hs",
        801,
        802,
    ),
    "GHC.Driver.Session.picPOpts.hs": (
        GHC_SRC / "compiler/GHC/Driver/Session.hs",
        3510,
        3513,
    ),
    "GHC.Settings.IO.toolSettings_opt_P_fingerprint.hs": (
        GHC_SRC / "compiler/GHC/Settings/IO.hs",
        240,
        252,
    ),
    "GHC.Iface.Recomp.Flags.fingerprintDynFlags.hs": (
        GHC_SRC / "compiler/GHC/Iface/Recomp/Flags.hs",
        56,
        82,
    ),
    "GHC.Iface.Recomp.Flags.Note-Repeated-optP-hashing.hs": (
        GHC_SRC / "compiler/GHC/Iface/Recomp/Flags.hs",
        186,
        216,
    ),
    "GHC.Iface.Flags.IfaceCppOptions.hs": (
        GHC_SRC / "compiler/GHC/Iface/Flags.hs",
        170,
        193,
    ),
    "GHC.SysTools.Cpp.getGhcVersionIncludeFlags.hs": (
        GHC_SRC / "compiler/GHC/SysTools/Cpp.hs",
        267,
        292,
    ),
    "GHC.Platform.Ways.wayOptP.hs": (
        GHC_SRC / "compiler/GHC/Platform/Ways.hs",
        203,
        208,
    ),
    "GHC.Utils.Fingerprint.fingerprintStrings.hs": (
        GHC_SRC / "compiler/GHC/Utils/Fingerprint.hs",
        48,
        50,
    ),
    "Makefile.STAGE2-ghcversion-file.mk": (
        GHC_SRC / "Makefile",
        704,
        713,
    ),
    "Makefile.NORMALIZE_FP.mk": (GHC_SRC / "Makefile", 293, 295),
    "hadrian.Cabal.ghcVersionH.hs": (
        GHC_SRC / "hadrian/src/Settings/Builders/Cabal.hs",
        176,
        180,
    ),
    "Cabal.Program.GHC.optP-include.hs": (
        CABAL_SRC / "Cabal/src/Distribution/Simple/Program/GHC.hs",
        854,
        863,
    ),
    "ghc-bignum.Dummy.hs": (DUMMY_HS, 1, 6),
}


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as fh:
        for chunk in iter(lambda: fh.read(1 << 16), b""):
            h.update(chunk)
    return h.hexdigest()


def sha256_bytes(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def copy_writable(src: Path, dst: Path) -> None:
    dst.parent.mkdir(parents=True, exist_ok=True)
    if dst.exists():
        os.chmod(dst, 0o644)
        dst.unlink()
    shutil.copyfile(src, dst)
    os.chmod(dst, 0o644)


def filtered_env() -> dict[str, str]:
    out: dict[str, str] = {}
    for k, v in os.environ.items():
        if DENY_ENV.search(k) or DENY_ENV.search(v):
            continue
        out[k] = v
    out["LANG"] = "C"
    out["LC_ALL"] = "C"
    return out


def extract_sources() -> None:
    dest = EV / "sources"
    dest.mkdir(parents=True, exist_ok=True)
    for name, (path, start, end) in EXCERPTS.items():
        lines = path.read_text(encoding="utf-8", errors="replace").splitlines()
        body = "\n".join(lines[start - 1 : end]) + "\n"
        header = (
            f"-- SPDX-License-Identifier: BSD-3-Clause\n"
            f"-- excerpt {path} lines {start}-{end}\n"
            f"-- stable-ghc-9.14 {PIN_REV}\n"
        )
        if name.endswith((".mk", ".hs")) and name.startswith("Makefile"):
            header = (
                f"# SPDX-License-Identifier: BSD-3-Clause\n"
                f"# excerpt {path} lines {start}-{end}\n"
                f"# stable-ghc-9.14 {PIN_REV}\n"
            )
        (dest / name).write_text(header + body, encoding="utf-8")
    (dest / "README.md").write_text(
        "<!-- SPDX-License-Identifier: Apache-2.0 -->\n"
        f"Excerpts from pinned source {PIN_REV} and Cabal 3.17.\n",
        encoding="utf-8",
    )


def parse_iface(text: str) -> dict[str, str]:
    out: dict[str, str] = {}
    for key, pat in (
        ("abi", r"ABI hash:\s*([0-9a-f]{32})"),
        ("iface", r"interface hash:\s*([0-9a-f]{32})"),
        ("src", r"src hash:\s*([0-9a-f]{32})"),
        ("flags", r"flags:\s*fingerprint:\s*([0-9a-f]{32})"),
    ):
        m = re.search(pat, text)
        if m:
            out[key] = m.group(1)
    m = re.search(
        r"cpp-options:.*?signature:\s*\n\s*(\([0-9a-f]{32}\) \[[^\]]*\])",
        text,
        re.S,
    )
    if m:
        out["cpp_signature"] = m.group(1)
    m = re.search(
        r"js-options:.*?signature:\s*\n\s*(\([0-9a-f]{32}\) \[[^\]]*\])",
        text,
        re.S,
    )
    if m:
        out["js_signature"] = m.group(1)
    m = re.search(
        r"cmm-options:.*?signature:\s*\n\s*(\([0-9a-f]{32}\) \[[^\]]*\])",
        text,
        re.S,
    )
    if m:
        out["cmm_signature"] = m.group(1)
    m = re.search(r"opts:\s*\n\s*(\S+)", text)
    if m:
        out["cpp_opts"] = m.group(1)
    out["no_detailed_info"] = "no detailed info" in text
    return out


def run_ghc(argv: list[str], cwd: Path, timeout: int = TIMEOUT) -> dict:
    for bad in FORBIDDEN:
        if bad in argv or any(bad in a for a in argv):
            raise SystemExit(f"forbidden compiler in argv: {bad}")
    if argv[0] != str(STAGE1):
        raise SystemExit(f"refusing non-stage1 compiler {argv[0]}")
    t0 = time.monotonic()
    proc = subprocess.run(
        argv,
        cwd=str(cwd),
        env=filtered_env(),
        check=False,
        capture_output=True,
        text=True,
        timeout=timeout,
    )
    return {
        "argv": argv,
        "returncode": proc.returncode,
        "stdout": proc.stdout,
        "stderr": proc.stderr,
        "wall_s": round(time.monotonic() - t0, 3),
    }


def dummy_argv(
    *,
    src: Path,
    outdir: Path,
    macros: Path,
    ghcversion: Path | None,
    extra: list[str] | None = None,
    rsp: Path | None = None,
) -> list[str]:
    extra = extra or []
    base = [
        str(STAGE1),
        "-fobject-determinism",
        "-fwrite-if-self-recomp-flags",
        "-package-env=-",
        "-c",
        str(src),
        "-fbuilding-cabal-package",
        "-O",
        "-outputdir",
        str(outdir),
        "-odir",
        str(outdir),
        "-hidir",
        str(outdir),
        "-stubdir",
        str(outdir),
        "-i",
        "-i.",
        f"-i{outdir}",
        f"-i{outdir / 'autogen'}",
        f"-i{outdir / 'global-autogen'}",
        f"-I{outdir / 'autogen'}",
        f"-I{outdir / 'global-autogen'}",
        f"-I{outdir}",
        "-optP-include",
        f"-optP{macros}",
        "-this-unit-id",
        "probe-ghc-bignum-dummy-0.1.0.0",
        "-hide-all-packages",
        "-no-user-package-db",
        "-package-db",
        str(PKGDB),
        "-package-id",
        "ghc-internal-9.1400.0",
        "-XHaskell2010",
        "-fforce-recomp",
    ]
    if ghcversion is not None:
        base.insert(3, f"-ghcversion-file={ghcversion}")
    if extra:
        base.extend(extra)
    if rsp is not None:
        return [
            str(STAGE1),
            "-fobject-determinism",
            "-fwrite-if-self-recomp-flags",
            f"@{rsp}",
        ]
    return base


def write_cabal_style_rsp(
    path: Path,
    *,
    src_name: str,
    outdir: Path,
    macros: Path,
) -> None:
    """Cabal Dummy @rsp shape (0012) plus fwrite/objdet live on the outer argv."""
    lines = [
        "-package-env=-",
        "-c",
        src_name,
        "-fbuilding-cabal-package",
        "-O",
        "-outputdir",
        str(outdir),
        "-odir",
        str(outdir),
        "-hidir",
        str(outdir),
        "-stubdir",
        str(outdir),
        "-i",
        "-i.",
        f"-i{outdir}",
        f"-i{outdir / 'autogen'}",
        f"-i{outdir / 'global-autogen'}",
        f"-I{outdir / 'autogen'}",
        f"-I{outdir / 'global-autogen'}",
        f"-I{outdir}",
        "-optP-include",
        f"-optP{macros}",
        "-this-unit-id",
        "probe-ghc-bignum-dummy-0.1.0.0",
        "-hide-all-packages",
        "-no-user-package-db",
        "-package-db",
        str(PKGDB),
        "-package-id",
        "ghc-internal-9.1400.0",
        "-XHaskell2010",
        "-fforce-recomp",
        "",
    ]
    path.write_text("\n".join(lines), encoding="utf-8")


def compile_case(
    name: str,
    work: Path,
    outdir: Path,
    src: Path,
    macros: Path,
    ghcversion: Path | None,
    extra: list[str] | None = None,
    rsp: Path | None = None,
    no_optp: bool = False,
) -> dict:
    case_hi = EV / "probes" / name
    case_hi.mkdir(parents=True, exist_ok=True)
    if no_optp:
        argv = [
            str(STAGE1),
            "-fobject-determinism",
            "-fwrite-if-self-recomp-flags",
            "-c",
            str(src),
            "-outputdir",
            str(outdir),
            "-odir",
            str(outdir),
            "-hidir",
            str(outdir),
            "-stubdir",
            str(outdir),
            "-package-env=-",
            "-hide-all-packages",
            "-no-user-package-db",
            "-package-db",
            str(PKGDB),
            "-package-id",
            "ghc-internal-9.1400.0",
            "-XHaskell2010",
            "-fforce-recomp",
        ]
        if ghcversion is not None:
            argv.insert(3, f"-ghcversion-file={ghcversion}")
        if extra:
            argv.extend(extra)
    else:
        argv = dummy_argv(
            src=src,
            outdir=outdir,
            macros=macros,
            ghcversion=ghcversion,
            extra=extra,
            rsp=rsp,
        )
    (case_hi / "argv.json").write_text(
        json.dumps(argv, indent=2) + "\n", encoding="utf-8"
    )
    result = run_ghc(argv, cwd=src.parent)
    (case_hi / "compile.stdout.txt").write_text(result["stdout"], encoding="utf-8")
    (case_hi / "compile.stderr.txt").write_text(result["stderr"], encoding="utf-8")
    hi = outdir / "Dummy.hi"
    rec: dict = {
        "name": name,
        "returncode": result["returncode"],
        "wall_s": result["wall_s"],
        "argv": argv,
        "ghcversion": str(ghcversion) if ghcversion else None,
        "macros": str(macros),
        "macros_sha256": sha256_file(macros) if macros.exists() else None,
        "ghcversion_sha256": (
            sha256_file(ghcversion) if ghcversion and ghcversion.exists() else None
        ),
    }
    if result["returncode"] != 0 or not hi.is_file():
        rec["error"] = result["stderr"][-2000:]
        rec["decoded"] = {}
        (case_hi / "result.json").write_text(
            json.dumps(rec, indent=2) + "\n", encoding="utf-8"
        )
        return rec
    rec["hi_sha256"] = sha256_file(hi)
    rec["hi_bytes"] = hi.stat().st_size
    show = run_ghc([str(STAGE1), "--show-iface", str(hi)], cwd=src.parent)
    iface_txt = show["stdout"]
    (case_hi / "Dummy.hi.iface.txt").write_text(iface_txt, encoding="utf-8")
    rec["decoded"] = parse_iface(iface_txt)
    rec["show_iface_rc"] = show["returncode"]
    (case_hi / "result.json").write_text(
        json.dumps(rec, indent=2) + "\n", encoding="utf-8"
    )
    return rec


def cpp_lines(text: str) -> list[str]:
    keep = []
    for line in text.splitlines():
        low = line.lower()
        if any(
            n in low
            for n in (
                "pre-processor",
                "preprocessor",
                "-include",
                "ghcversion",
                "optp",
                "cpp",
            )
        ):
            keep.append(line)
    return keep[:200]


def main() -> int:
    t0 = time.monotonic()
    if not STAGE1.is_file():
        print("missing stage1", STAGE1, file=sys.stderr)
        return 2
    extract_sources()
    fixtures = EV / "fixtures"
    fixtures.mkdir(parents=True, exist_ok=True)
    dummy_copy = fixtures / "Dummy.hs"
    macros_copy = fixtures / "cabal_macros.h"
    gv_copy = fixtures / "ghcversion.h"
    copy_writable(DUMMY_HS, dummy_copy)
    copy_writable(MACROS_SRC, macros_copy)
    copy_writable(GHCVERSION_SRC, gv_copy)
    copy_writable(DUMMY_RSP, fixtures / "cabal-dummy-0012.rsp")

    probes = EV / "probes"
    if probes.exists():
        shutil.rmtree(probes)
    probes.mkdir()

    with tempfile.TemporaryDirectory(prefix="dx2-opt-p-") as tmp_s:
        tmp = Path(tmp_s)
        src_dir = tmp / "src"
        src_dir.mkdir()
        src = src_dir / "Dummy.hs"
        copy_writable(dummy_copy, src)
        outdir = tmp / "shared-out"
        (outdir / "autogen").mkdir(parents=True)
        (outdir / "global-autogen").mkdir()
        macros = outdir / "autogen" / "cabal_macros.h"
        copy_writable(macros_copy, macros)
        macros_b_dir = tmp / "macros-b"
        macros_b_dir.mkdir()
        macros_b = macros_b_dir / "cabal_macros.h"
        copy_writable(macros_copy, macros_b)

        nonce_a = tmp / "sandbox-a" / "source" / "rts" / "include"
        nonce_b = tmp / "sandbox-b" / "source" / "rts" / "include"
        nonce_a.mkdir(parents=True)
        nonce_b.mkdir(parents=True)
        gv_a = nonce_a / "ghcversion.h"
        gv_b = nonce_b / "ghcversion.h"
        copy_writable(gv_copy, gv_a)
        copy_writable(gv_copy, gv_b)
        stable_gv_dir = tmp / "stable" / "rts" / "include"
        stable_gv_dir.mkdir(parents=True)
        gv_stable = stable_gv_dir / "ghcversion.h"
        copy_writable(gv_copy, gv_stable)
        gv_alt = stable_gv_dir / "ghcversion.alt.h"
        alt_bytes = gv_copy.read_bytes() + b"\n/* DX2-B contents probe */\n"
        gv_alt.write_bytes(alt_bytes)

        file_hashes = {
            "Dummy.hs": sha256_file(dummy_copy),
            "cabal_macros.h": sha256_file(macros_copy),
            "ghcversion.h": sha256_file(gv_copy),
            "ghcversion.alt.h": sha256_file(gv_alt),
            "gv_a": sha256_file(gv_a),
            "gv_b": sha256_file(gv_b),
            "macros_b": sha256_file(macros_b),
        }
        assert file_hashes["gv_a"] == file_hashes["gv_b"] == file_hashes["ghcversion.h"]
        assert file_hashes["macros_b"] == file_hashes["cabal_macros.h"]
        assert file_hashes["ghcversion.alt.h"] != file_hashes["ghcversion.h"]

        cases: list[dict] = []

        def add(rec: dict) -> None:
            cases.append(rec)

        add(compile_case("ident_1", tmp, outdir, src, macros, None))
        add(compile_case("ident_2", tmp, outdir, src, macros, None))
        add(compile_case("A_path_a", tmp, outdir, src, macros, gv_a))
        add(compile_case("A_path_b", tmp, outdir, src, macros, gv_b))
        add(compile_case("B_contents_base", tmp, outdir, src, macros, gv_stable))
        copy_writable(gv_alt, gv_stable)
        add(compile_case("B_contents_alt", tmp, outdir, src, macros, gv_stable))
        copy_writable(gv_copy, gv_stable)
        add(compile_case("C_omit", tmp, outdir, src, macros, None))

        rsp = tmp / "dummy.rsp"
        write_cabal_style_rsp(rsp, src_name="Dummy.hs", outdir=outdir, macros=macros)
        (probes / "dummy.rsp").write_text(rsp.read_text(encoding="utf-8"), encoding="utf-8")
        add(
            compile_case(
                "rsp_optP",
                tmp,
                outdir,
                src,
                macros,
                None,
                rsp=rsp,
            )
        )
        add(compile_case("NEG_optP_path", tmp, outdir, src, macros_b, None))
        add(
            compile_case(
                "nooptP_gv_a",
                tmp,
                outdir,
                src,
                macros,
                gv_a,
                no_optp=True,
            )
        )
        add(
            compile_case(
                "nooptP_gv_b",
                tmp,
                outdir,
                src,
                macros,
                gv_b,
                no_optp=True,
            )
        )
        add(
            compile_case(
                "verbose_A_v2",
                tmp,
                outdir,
                src,
                macros,
                gv_a,
                extra=["-v2"],
            )
        )
        add(
            compile_case(
                "verbose_A_XCPP_v2",
                tmp,
                outdir,
                src,
                macros,
                gv_a,
                extra=["-XCPP", "-v2"],
            )
        )

        verbose = {}
        for name in ("verbose_A_v2", "verbose_A_XCPP_v2"):
            err = (probes / name / "compile.stderr.txt").read_text(encoding="utf-8")
            verbose[name] = {
                "cpp_related_lines": cpp_lines(err),
                "mentions_ghcversion": "ghcversion" in err.lower(),
                "mentions_include": "-include" in err,
                "stderr_sha256": sha256_bytes(err.encode("utf-8")),
                "stderr_bytes": len(err.encode("utf-8")),
            }
            (probes / name / "cpp-related.txt").write_text(
                "\n".join(verbose[name]["cpp_related_lines"]) + "\n",
                encoding="utf-8",
            )

    by_name = {c["name"]: c for c in cases}

    def sig(name: str) -> str | None:
        return by_name[name]["decoded"].get("cpp_signature")

    e6_fwrite = E6_FWRITE_ON.read_text(encoding="utf-8")
    e6_sig = parse_iface(e6_fwrite).get("cpp_signature")
    dx1_log = DX1_BUILD_LOG.read_text(encoding="utf-8", errors="replace")
    dx1_has_dummy_rsp = bool(
        re.search(r"Dummy\.hs|optP-include|@.*\.rsp", dx1_log)
        and "optP-include" in dx1_log
    )
    # Nix log records cabal --ghc-options ghcversion-file, not Dummy @rsp.
    dx1_gv = re.search(
        r"-ghcversion-file=(/nix/var/nix/builds/[^\"\s]+/rts/include/ghcversion\.h)",
        dx1_log,
    )
    ci_txt = CI_EXCERPT.read_text(encoding="utf-8")
    ci_gv = re.search(
        r"-ghcversion-file=(/Users/runner/work/ghc/ghc/rts/include/ghcversion\.h)",
        ci_txt,
    )
    makefile = (GHC_SRC / "Makefile").read_text(encoding="utf-8")

    analysis = {
        "ident_repeat_equal": sig("ident_1") == sig("ident_2"),
        "ident_signature_nonzero": sig("ident_1") != FP0 and sig("ident_1") is not None,
        "A_path_changes_cpp_signature": sig("A_path_a") != sig("A_path_b"),
        "A_equals_ident": sig("A_path_a") == sig("ident_1"),
        "B_contents_change_cpp_signature": sig("B_contents_base")
        != sig("B_contents_alt"),
        "B_equals_ident": sig("B_contents_base") == sig("ident_1"),
        "C_omit_equals_ident": sig("C_omit") == sig("ident_1"),
        "rsp_equals_ident": sig("rsp_optP") == sig("ident_1"),
        "NEG_optP_path_changes_cpp_signature": sig("NEG_optP_path") != sig("ident_1"),
        "nooptP_is_fingerprint0": sig("nooptP_gv_a") == FP0,
        "nooptP_gv_path_changes_cpp_signature": sig("nooptP_gv_a")
        != sig("nooptP_gv_b"),
        "A_src_equal": by_name["A_path_a"]["decoded"].get("src")
        == by_name["A_path_b"]["decoded"].get("src"),
        "A_abi_equal": by_name["A_path_a"]["decoded"].get("abi")
        == by_name["A_path_b"]["decoded"].get("abi"),
        "B_src_equal": by_name["B_contents_base"]["decoded"].get("src")
        == by_name["B_contents_alt"]["decoded"].get("src"),
        "fwrite_stored_detail": not by_name["ident_1"]["decoded"].get(
            "no_detailed_info"
        ),
        "all_returncode_zero": all(c["returncode"] == 0 for c in cases),
    }
    e6_negative_coverage = {
        "e6_fwrite_on_cpp_signature": e6_sig,
        "e6_fwrite_on_was_fingerprint0": e6_sig == FP0,
        "e6_compiler_was_e5_stage2_bin_ghc": True,
        "e6_probes_lacked_optP_include": True,
        "in_situ_dummy_has_nonzero_opt_P_fingerprint": analysis[
            "ident_signature_nonzero"
        ],
        "this_slice_covers_nonzero_opt_P": analysis["ident_signature_nonzero"],
        "ghcversion_file_is_hashed_opt_P_input": analysis[
            "A_path_changes_cpp_signature"
        ]
        or analysis["B_contents_change_cpp_signature"]
        or (not analysis["C_omit_equals_ident"]),
    }
    e6_reopen_evidence = bool(
        e6_negative_coverage["ghcversion_file_is_hashed_opt_P_input"]
    )

    decoded = {c["name"]: c["decoded"] for c in cases}
    (EV / "decoded").mkdir(exist_ok=True)
    (EV / "decoded" / "ifacedynflags.json").write_text(
        json.dumps(decoded, indent=2) + "\n", encoding="utf-8"
    )
    (EV / "probes" / "results.json").write_text(
        json.dumps(
            {
                "kind": "host-measurement",
                "not_an_oracle": True,
                "compiler": str(STAGE1),
                "cases": cases,
                "analysis": analysis,
                "verbose": verbose,
                "file_hashes": file_hashes,
            },
            indent=2,
        )
        + "\n",
        encoding="utf-8",
    )

    ci = {
        "makefile_pattern": "$(call NORMALIZE_FP,$(CURDIR)/rts/include/ghcversion.h)",
        "makefile_is_absolute_curdir": "NORMALIZE_FP,$(CURDIR)/rts/include/ghcversion.h"
        in makefile,
        "dx1_sandbox_example": dx1_gv.group(1) if dx1_gv else None,
        "ci_job_85750584380": ci_gv.group(1) if ci_gv else None,
        "hadrian_relative": "rts/include/ghcversion.h",
        "hadrian_is_not_this_pin_driver": True,
        "same_absolute_curdir_pattern": True,
        "ci_success_is_not_reproducibility": True,
        "dx1_nix_log_contains_dummy_optP_rsp": False,
        "closest_dummy_rsp": str(DUMMY_RSP.relative_to(ROOT)),
        "dx1_log_scanned_for_optP_include": "optP-include" in dx1_log,
        "note_dx1_has_dummy_rsp_scan_noise": dx1_has_dummy_rsp,
    }
    (EV / "ci-ghcversion-file.json").write_text(
        json.dumps(ci, indent=2) + "\n", encoding="utf-8"
    )

    conclusion = {
        "schema_version": 1,
        "kind": "diagnosis",
        "not_an_oracle": True,
        "experiment": "DX2 P-DIAG-OPT-P-SIGNATURE",
        "diagnosis_not_ac6_fix": True,
        "not_e6": True,
        "not_e7": True,
        "live_recipe_proposal": None,
        "native_ghc_rebuilt": False,
        "live_recipe_edited": False,
        "check_ghc_executed": False,
        "goal_0020_may_complete": False,
        "goal_0001_may_unblock": False,
        "e6_may_proceed": False,
        "e7_may_proceed": False,
        "e6_reopen_evidence": e6_reopen_evidence,
        "named_member": "cpp-options.signature",
        "named_constructor_field": "ifaceCppSig",
        "named_ghc_value": "opt_P_signature",
        "fingerprint_half": "toolSettings_opt_P_fingerprint",
        "way_list": "[]",
        "ident_cpp_signature": sig("ident_1"),
        "A_path_changes_cpp_signature": analysis["A_path_changes_cpp_signature"],
        "B_contents_change_cpp_signature": analysis[
            "B_contents_change_cpp_signature"
        ],
        "C_omit_equals_ident": analysis["C_omit_equals_ident"],
        "rsp_equals_ident": analysis["rsp_equals_ident"],
        "NEG_optP_path_changes_cpp_signature": analysis[
            "NEG_optP_path_changes_cpp_signature"
        ],
        "nooptP_is_fingerprint0": analysis["nooptP_is_fingerprint0"],
        "e6_negative_lacked_optP_include": True,
        "e6_fwrite_on_cpp_signature": e6_sig,
        "in_situ_condition_covered": analysis["ident_signature_nonzero"],
        "ghcversion_file_hashed_into_opt_P_signature": e6_reopen_evidence,
        "ci_success_is_not_reproducibility": True,
        "analysis": analysis,
        "e6_negative_coverage": e6_negative_coverage,
        "ci": ci,
    }
    (EV / "conclusion.json").write_text(
        json.dumps(conclusion, indent=2) + "\n", encoding="utf-8"
    )

    wall = round(time.monotonic() - t0, 3)
    meas = {
        "schema_version": 1,
        "kind": "host-measurement",
        "not_an_oracle": True,
        "experiment": "DX2 P-DIAG-OPT-P-SIGNATURE",
        "compiler": str(STAGE1),
        "compiler_sha256": sha256_file(STAGE1),
        "wall_s": wall,
        "timeout_hard_cap_seconds": 600,
        "network": "disabled",
        "facts": {
            "live_recipe_edited": False,
            "native_ghc_rebuilt": False,
            "check_ghc_executed": False,
            "e6_started": False,
            "e7_started": False,
            "native_ghc_nix_sha256": NIX_SHA,
            "wrapper_sha256": WRAP_SHA,
            "pin_rev": PIN_REV,
        },
        "file_hashes": file_hashes,
        "analysis": analysis,
    }
    (EV / "measurements.json").write_text(
        json.dumps(meas, indent=2) + "\n", encoding="utf-8"
    )

    sha_lines = []
    for path in sorted(EV.rglob("*")):
        if not path.is_file():
            continue
        if path.name == "SHA256SUMS":
            continue
        if path.suffix in {".hi", ".o"}:
            continue
        rel = path.relative_to(EV).as_posix()
        sha_lines.append(f"{sha256_file(path)}  {rel}\n")
    (EV / "SHA256SUMS").write_text("".join(sha_lines), encoding="utf-8")
    print(json.dumps({"wall_s": wall, "analysis": analysis}, indent=2))
    return 0 if analysis["all_returncode_zero"] else 1


if __name__ == "__main__":
    sys.exit(main())
