#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Bounded offline Cabal Dummy probes with argv-logging GHC wrapper.

No live recipe edit. No native-ghc derivation build. No check-ghc.
"""
from __future__ import annotations

import hashlib
import json
import os
import re
import shutil
import stat
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[4]
EV = Path(__file__).resolve().parent
ORIG = Path("/nix/store/llniv2pmphq6f86wqhg8iw8z48wl791x-ghc-jvm-native-oracle-9.14")
COPY = ROOT / ".cache/forensics/9zx9g6p3wiz6bbnvzmcbwk20l3idpnf6-ghc-jvm-native-oracle-9.14"
GHC_SRC = Path("/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source")
CABAL_SRC = Path("/nix/store/capwlpxvcr7gn2c19sdwbs56hmjyxw55-source")
CABAL = Path("/nix/store/psw1xriwr6fj4pf91wych1kizc75dcdj-cabal-install-3.17.0.1/bin/cabal")
REAL_GHC = ORIG / "bin/ghc"
REAL_GHC_PKG = ORIG / "cabal-store/stage1/host/aarch64-apple-darwin/bin/ghc-pkg"
WRAP_PY = EV / "ghc_argv_wrap.py"
READER = ORIG / "bin/ghc"

DENY_ENV = re.compile(
    r"(?i)(key|token|secret|password|passwd|credential|cookie|authorization|"
    r"aws|ssh|github|gitlab|openai|anthropic|grok|xai|netrc|pgp|gpg|askpass|"
    r"nix_ssl|cert|private)"
)
KEEP_ENV = {
    "PATH",
    "HOME",
    "TMPDIR",
    "TMP",
    "TEMP",
    "USER",
    "LOGNAME",
    "LANG",
    "LC_ALL",
    "LC_CTYPE",
    "TERM",
    "TZ",
    "NIX_PATH",
    "NIX_STORE",
    "NIX_PROFILES",
    "SYSTEM_CERTIFICATE_PATH",
    "SDKROOT",
    "MACOSX_DEPLOYMENT_TARGET",
    "ZERO_AR_DATE",
    "DEVELOPER_DIR",
    "COMMAND_MODE",
}


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as fh:
        for chunk in iter(lambda: fh.read(1 << 16), b""):
            h.update(chunk)
    return h.hexdigest()


def parse_iface(text: str) -> dict:
    out: dict = {}
    for key, pat in (
        ("ABI hash", r"ABI hash:\s*([0-9a-f]{32})"),
        ("interface hash", r"interface hash:\s*([0-9a-f]{32})"),
        ("src hash", r"src hash:\s*([0-9a-f]{32})"),
        ("flags fingerprint", r"flags:\s*fingerprint:\s*([0-9a-f]{32})"),
        ("opt hash", r"opt hash:\s*([0-9a-f]{32})"),
    ):
        m = re.search(pat, text)
        if m:
            out[key] = m.group(1)
    out["has_detailed_flags"] = "no detailed info, recompile with -fwrite-if-self-recomp-flags" not in text
    m = re.search(r"includes:\n(?:.*\n){0,12}", text)
    if m:
        out["includes_block"] = m.group(0)
    return out


def search_e5_rsp() -> dict:
    hits: list[str] = []
    for root in (ORIG, COPY):
        if not root.is_dir():
            continue
        for dirpath, dirnames, filenames in os.walk(root, followlinks=False):
            for fn in filenames:
                low = fn.lower()
                if low.endswith((".rsp", ".response")) or low in {"ghc.rsp", "ghci.rsp"}:
                    hits.append(str(Path(dirpath) / fn))
    rec = {
        "kind": "fact",
        "orig": str(ORIG),
        "copy": str(COPY),
        "rsp_hits": hits,
        "n_hits": len(hits),
        "dummy_hi_orig": str(
            ORIG / "stage2/build/host/aarch64-apple-darwin/ghc-bignum-1.4/build/Dummy.hi"
        ),
        "dummy_hi_copy": str(
            COPY / "stage2/build/host/aarch64-apple-darwin/ghc-bignum-1.4/build/Dummy.hi"
        ),
        "note": "Cabal 3.17 withTempFileEx deletes ghc.rsp after GHC returns (optKeepTempFiles default False).",
    }
    (EV / "e5-search" / "rsp-inventory.json").write_text(json.dumps(rec, indent=2) + "\n", encoding="utf-8")
    return rec


def copy_sources() -> None:
    d = EV / "sources"
    d.mkdir(exist_ok=True)
    mapping = {
        GHC_SRC / "libraries/ghc-bignum/Dummy.hs": d / "ghc-bignum.Dummy.hs",
        GHC_SRC / "libraries/ghc-prim/Dummy.hs": d / "ghc-prim.Dummy.hs",
        CABAL_SRC / "Cabal/src/Distribution/Simple/Program/GHC.hs": d / "Cabal.Program.GHC.runGHCWithResponseFile.hs",
        CABAL_SRC / "Cabal/src/Distribution/Simple/Program/ResponseFile.hs": d / "Cabal.Program.ResponseFile.hs",
        CABAL_SRC / "Cabal/src/Distribution/Simple/GHC/Build/Modules.hs": d / "Cabal.GHC.Build.Modules.runGhcProg.hs",
        CABAL_SRC / "Cabal/src/Distribution/Simple/Utils.hs": d / "Cabal.Utils.withTempFileEx.hs",
    }
    # excerpts rather than full GHC.hs
    ghc = (CABAL_SRC / "Cabal/src/Distribution/Simple/Program/GHC.hs").read_text(encoding="utf-8", errors="replace").splitlines(True)
    (d / "Cabal.Program.GHC.runGHCWithResponseFile.hs").write_text(
        "-- excerpt lines 659-702 runGHCWithResponseFile ghc.rsp\n" + "".join(ghc[658:702]),
        encoding="utf-8",
    )
    mod = (CABAL_SRC / "Cabal/src/Distribution/Simple/GHC/Build/Modules.hs").read_text(encoding="utf-8", errors="replace").splitlines(True)
    (d / "Cabal.GHC.Build.Modules.runGhcProg.hs").write_text(
        "-- excerpt lines 156-178 ghc.rsp + componentGhcOptions\n" + "".join(mod[155:178]),
        encoding="utf-8",
    )
    utils = (CABAL_SRC / "Cabal/src/Distribution/Simple/Utils.hs").read_text(encoding="utf-8", errors="replace").splitlines(True)
    (d / "Cabal.Utils.withTempFileEx.hs").write_text(
        "-- excerpt lines 1873-1920 TempFileOptions / withTempFileEx getTemporaryDirectory\n"
        + "".join(utils[1872:1920]),
        encoding="utf-8",
    )
    shutil.copyfile(CABAL_SRC / "Cabal/src/Distribution/Simple/Program/ResponseFile.hs", d / "Cabal.Program.ResponseFile.hs")
    shutil.copyfile(GHC_SRC / "libraries/ghc-bignum/Dummy.hs", d / "ghc-bignum.Dummy.hs")
    shutil.copyfile(GHC_SRC / "libraries/ghc-prim/Dummy.hs", d / "ghc-prim.Dummy.hs")
    (d / "README.md").write_text(
        "Pinned excerpts. ghc-src 2c2ebfa8. cabal-src 01d053ac.\n",
        encoding="utf-8",
    )


def write_pkg(dest: Path, name: str, dummy_src: Path) -> None:
    dest.mkdir(parents=True, exist_ok=True)
    shutil.copyfile(dummy_src, dest / "Dummy.hs")
    (dest / f"{name}.cabal").write_text(
        f"""cabal-version: 2.0
name: {name}
version: 0.1.0.0
build-type: Simple
library
  default-language: Haskell2010
  exposed-modules: Dummy
  hs-source-dirs: .
  build-depends: base, ghc-internal
""",
        encoding="utf-8",
    )


def sanitize_env(home: Path, tmp: Path) -> dict[str, str]:
    env: dict[str, str] = {}
    for k, v in os.environ.items():
        if k not in KEEP_ENV:
            continue
        if DENY_ENV.search(k) or DENY_ENV.search(v):
            continue
        env[k] = v
    env["HOME"] = str(home)
    env["TMPDIR"] = str(tmp)
    env["TMP"] = str(tmp)
    env["TEMP"] = str(tmp)
    env["CABAL_DIR"] = str(home / "cabal")
    path = env.get("PATH", "/usr/bin:/bin")
    env["PATH"] = path
    return env


def write_wrap_bin(wrap_bin: Path, logdir: Path) -> Path:
    wrap_bin.mkdir(parents=True, exist_ok=True)
    ghc = wrap_bin / "ghc"
    ghc.write_text(
        "#!/bin/sh\n"
        "# SPDX-License-Identifier: Apache-2.0\n"
        f'exec {sys.executable} "{WRAP_PY}" "$@"\n',
        encoding="utf-8",
    )
    ghc.chmod(ghc.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    pkg = wrap_bin / "ghc-pkg"
    db = ORIG / "lib/package.conf.d"
    pkg.write_text(
        "#!/bin/sh\n"
        "# SPDX-License-Identifier: Apache-2.0\n"
        f'exec "{REAL_GHC_PKG}" --global-package-db "{db}" "$@"\n',
        encoding="utf-8",
    )
    pkg.chmod(pkg.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    ar = wrap_bin / "ar"
    ar.write_text(
        "#!/bin/sh\n"
        "# SPDX-License-Identifier: Apache-2.0\n"
        f'exec {sys.executable} "{EV / "ar_rsp_wrap.py"}" "$@"\n',
        encoding="utf-8",
    )
    ar.chmod(ar.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    return ghc


def hashed_subset(argv: list[str]) -> dict:
    includes = [a for a in argv if a.startswith("-I")]
    optp = [a for a in argv if a.startswith("-optP")]
    output = []
    i = 0
    while i < len(argv):
        if argv[i] in {"-outputdir", "-odir", "-hidir", "-stubdir", "-hiedir"} and i + 1 < len(argv):
            output.append(argv[i] + " " + argv[i + 1])
            i += 2
            continue
        i += 1
    pic = [a for a in argv if a in {"-fPIC", "-fno-PIC"}]
    objdet = [a for a in argv if "object-determinism" in a]
    ghcversion = [a for a in argv if a.startswith("-ghcversion-file")]
    nouuid = [a for a in argv if "no_uuid" in a]
    optc = [a for a in argv if a.startswith("-optc")]
    imports = [a for a in argv if a.startswith("-i") and a != "-i"]
    return {
        "minus_I": includes,
        "optP": optp,
        "output_dirs": output,
        "pic": pic,
        "object_determinism": objdet,
        "ghcversion_file": ghcversion,
        "no_uuid": nouuid,
        "optc": optc,
        "import_paths": imports,
    }


def run_cabal(name: str, src: Path, tmp: Path, builddir: Path, storedir: Path, wrap_ghc: Path, extra_ghc: list[str], env_base: dict[str, str], logdir: Path) -> dict:
    home = src.parent / f"home-{name}"
    home.mkdir(parents=True, exist_ok=True)
    cabal_dir = home / "cabal"
    cabal_dir.mkdir(parents=True, exist_ok=True)
    cfg = home / "config"
    cfg.write_text("offline: True\n", encoding="utf-8")
    env = dict(env_base)
    env["HOME"] = str(home)
    env["TMPDIR"] = str(tmp)
    env["TMP"] = str(tmp)
    env["TEMP"] = str(tmp)
    env["CABAL_DIR"] = str(cabal_dir)
    env["PROBE_REAL_GHC"] = str(REAL_GHC)
    env["PROBE_LOGDIR"] = str(logdir)
    env["PATH"] = str(wrap_ghc.parent) + ":" + env.get("PATH", "/usr/bin:/bin")
    tmp.mkdir(parents=True, exist_ok=True)
    builddir.mkdir(parents=True, exist_ok=True)
    storedir.mkdir(parents=True, exist_ok=True)
    argv = [
        str(CABAL),
        "--offline",
        f"--config-file={cfg}",
        f"--store-dir={storedir}",
        "build",
        f"--builddir={builddir}",
        f"--with-compiler={wrap_ghc}",
        f"--with-hc-pkg={wrap_ghc.parent / 'ghc-pkg'}",
        "all",
    ]
    for g in extra_ghc:
        argv.extend(["--ghc-options", g])
    log = logdir / "cabal.log"
    proc = subprocess.run(
        argv,
        cwd=src,
        env=env,
        check=False,
        capture_output=True,
        text=True,
        timeout=180,
    )
    log.write_text(proc.stdout + "\n--- STDERR ---\n" + proc.stderr, encoding="utf-8")
    his = sorted(builddir.rglob("Dummy.hi"))
    dumps = []
    for hi in his:
        dump = subprocess.run(
            [str(READER), "--show-iface", str(hi)],
            check=False,
            capture_output=True,
            text=True,
            timeout=30,
        ).stdout
        rel = str(hi.relative_to(builddir))
        (logdir / (rel.replace("/", "_") + ".iface.txt")).parent.mkdir(parents=True, exist_ok=True)
        outp = logdir / (rel.replace("/", "_") + ".iface.txt")
        outp.write_text(dump, encoding="utf-8")
        dumps.append(
            {
                "hi": str(hi),
                "rel": rel,
                "sha256": sha256_file(hi),
                "bytes": hi.stat().st_size,
                "parsed": parse_iface(dump),
                "dump": str(outp),
            }
        )
    compiles = []
    for p in sorted(logdir.glob("*-argv.json")):
        rec = json.loads(p.read_text(encoding="utf-8"))
        if rec.get("compile"):
            compiles.append(rec)
    return {
        "name": name,
        "returncode": proc.returncode,
        "argv": argv,
        "src": str(src),
        "tmpdir": str(tmp),
        "builddir": str(builddir),
        "storedir": str(storedir),
        "dummy_hi": dumps,
        "n_compile_invocations": len(compiles),
        "compile_invocations": compiles,
        "stderr_tail": proc.stderr[-4000:],
    }


def main() -> int:
    assert ROOT.name == "jvm-ghc" or (ROOT / "nix/native-ghc.nix").is_file()
    assert REAL_GHC.is_file(), REAL_GHC
    assert CABAL.is_file(), CABAL
    assert COPY.is_dir(), COPY
    assert not (COPY / "bin/ghc").samefile(REAL_GHC)
    search = search_e5_rsp()
    copy_sources()
    work = Path("/tmp/cabal-dummy-rsp-argv")
    if work.exists():
        shutil.rmtree(work)
    work.mkdir()
    src_a = work / "src-a"
    src_b = work / "src-b"
    src_neg = work / "src-neg"
    for src in (src_a, src_b, src_neg):
        write_pkg(src / "probe-ghc-bignum-dummy", "probe-ghc-bignum-dummy", GHC_SRC / "libraries/ghc-bignum/Dummy.hs")
        write_pkg(src / "probe-ghc-prim-dummy", "probe-ghc-prim-dummy", GHC_SRC / "libraries/ghc-prim/Dummy.hs")
        (src / "cabal.project").write_text(
            "packages: probe-ghc-bignum-dummy probe-ghc-prim-dummy\n"
            "tests: False\n"
            "benchmarks: False\n",
            encoding="utf-8",
        )
    stable_build = work / "stable" / "build"
    stable_store = work / "stable" / "store"
    neg_build = work / "neg" / "build"
    neg_store = work / "neg" / "store"
    inc_neg = work / "neg-include"
    inc_neg.mkdir(parents=True)
    tmp_a = work / "tmp-a"
    tmp_b = work / "tmp-b"
    tmp_neg = work / "tmp-neg"
    wrap_bin = work / "wrap" / "bin"
    # shared wrap; per-probe LOGDIR
    results = []

    def one(name: str, src: Path, tmp: Path, build: Path, store: Path, extra: list[str]) -> dict:
        if build.exists():
            shutil.rmtree(build)
        if store.exists():
            shutil.rmtree(store)
        logdir = EV / "probes" / name
        if logdir.exists():
            shutil.rmtree(logdir)
        logdir.mkdir(parents=True)
        env = sanitize_env(work / f"home-{name}", tmp)
        # rewrite wrap each time so we could vary; wrap uses env PROBE_*
        ghc = write_wrap_bin(wrap_bin, logdir)
        rec = run_cabal(name, src, tmp, build, store, ghc, extra, env, logdir)
        rec["env_names"] = sorted(env.keys())
        rec["extra_ghc"] = extra
        (logdir / "result.json").write_text(json.dumps(rec, indent=2) + "\n", encoding="utf-8")
        return rec

    a = one("A-stable-src-a", src_a, tmp_a, stable_build, stable_store, [])
    b = one("B-stable-src-b", src_b, tmp_b, stable_build, stable_store, [])
    neg = one("NEG-diff-outputdir", src_neg, tmp_neg, neg_build, neg_store, [])

    def compile_hashed(rec: dict) -> list[dict]:
        out = []
        for inv in rec.get("compile_invocations", []):
            hs = hashed_subset(inv["expanded_argv"])
            out.append({"seq": inv["seq"], "hashed": hs, "n_expanded": len(inv["expanded_argv"])})
        return out

    analysis = {
        "e5_rsp_hits": search["n_hits"],
        "A_ok": bool(a["dummy_hi"]) and a["n_compile_invocations"] > 0,
        "B_ok": bool(b["dummy_hi"]) and b["n_compile_invocations"] > 0,
        "NEG_ok": bool(neg["dummy_hi"]) and neg["n_compile_invocations"] > 0,
        "A_cabal_rc": a["returncode"],
        "B_cabal_rc": b["returncode"],
        "NEG_cabal_rc": neg["returncode"],
        "A_flags": [d["parsed"].get("flags fingerprint") for d in a["dummy_hi"]],
        "B_flags": [d["parsed"].get("flags fingerprint") for d in b["dummy_hi"]],
        "NEG_flags": [d["parsed"].get("flags fingerprint") for d in neg["dummy_hi"]],
        "A_vs_B_flags_equal": [d["parsed"].get("flags fingerprint") for d in a["dummy_hi"]]
        == [d["parsed"].get("flags fingerprint") for d in b["dummy_hi"]]
        and bool(a["dummy_hi"]),
        "A_vs_NEG_flags_equal": [d["parsed"].get("flags fingerprint") for d in a["dummy_hi"]]
        == [d["parsed"].get("flags fingerprint") for d in neg["dummy_hi"]]
        and bool(a["dummy_hi"]),
        "A_hashed": compile_hashed(a),
        "B_hashed": compile_hashed(b),
        "NEG_hashed": compile_hashed(neg),
    }

    def norm_paths(obj, src: str, tmp: str, build: str, store: str) -> object:
        s = json.dumps(obj)
        s = s.replace(src, "$SRC").replace(tmp, "$TMP").replace(build, "$BUILD").replace(store, "$STORE")
        return json.loads(s)

    analysis["A_hashed_norm"] = norm_paths(analysis["A_hashed"], a["src"], a["tmpdir"], a["builddir"], a["storedir"])
    analysis["B_hashed_norm"] = norm_paths(analysis["B_hashed"], b["src"], b["tmpdir"], b["builddir"], b["storedir"])
    analysis["A_B_hashed_norm_equal"] = analysis["A_hashed_norm"] == analysis["B_hashed_norm"]
    analysis["NEG_hashed_norm"] = norm_paths(
        analysis["NEG_hashed"], neg["src"], neg["tmpdir"], neg["builddir"], neg["storedir"]
    )
    analysis["A_NEG_builddir_differs"] = a["builddir"] != neg["builddir"]
    analysis["e6_in_compile_argv"] = any(analysis["A_hashed"] and h["hashed"]["ghcversion_file"] for h in analysis["A_hashed"])
    analysis["e7_in_compile_argv"] = any(analysis["A_hashed"] and h["hashed"]["no_uuid"] for h in analysis["A_hashed"])

    proven = None
    if analysis["A_ok"] and analysis["B_ok"] and analysis["A_vs_B_flags_equal"] and analysis["A_B_hashed_norm_equal"]:
        proven = None
        analysis["approach"] = "sufficient-to-falsify-source-tmp-leak"
        analysis["reason"] = (
            "Two clean Cabal Dummy builds with identical --builddir/--store-dir and different "
            "source/tmp roots produced equal flags hashes and equal source/tmp-normalized hashed argv."
        )
    elif analysis["A_ok"] and analysis["B_ok"] and not analysis["A_vs_B_flags_equal"]:
        analysis["approach"] = "found-difference"
        analysis["reason"] = "Flags hashes differ despite intended-stable output paths; inspect hashed argv."
        proven = "inspect"
    else:
        analysis["approach"] = "insufficient-or-failed"
        analysis["reason"] = "A Cabal probe failed or produced no Dummy.hi compile logs."

    analysis["negative_outputdir_changes_flags"] = (
        analysis["NEG_ok"] and analysis["A_ok"] and not analysis["A_vs_NEG_flags_equal"]
    )
    analysis["live_recipe_proposal"] = None
    analysis["e6_may_proceed"] = False
    analysis["e7_may_proceed"] = False

    meas = {
        "schema_version": 1,
        "kind": "host-measurement",
        "not_an_oracle": True,
        "recorded_at_utc": "2026-08-21T08:22:00Z",
        "head": subprocess.check_output(["git", "rev-parse", "HEAD"], cwd=ROOT, text=True).strip(),
        "experiment": "cabal-dummy-rsp-argv",
        "facts": {
            "live_recipe_edited": False,
            "native_ghc_rebuilt": False,
            "check_ghc_executed": False,
            "e6_started": False,
            "e7_started": False,
            "oracle_expected_0001": "absent",
            "real_ghc": str(REAL_GHC),
            "cabal": str(CABAL),
            "native_ghc_nix_sha256": sha256_file(ROOT / "nix/native-ghc.nix"),
            "wrapper_sha256": sha256_file(ROOT / "nix/cabal-e1-storedir-wrapper.py"),
        },
        "e5_search": search,
        "analysis": analysis,
        "A": {k: a[k] for k in a if k != "compile_invocations"},
        "B": {k: b[k] for k in b if k != "compile_invocations"},
        "NEG": {k: neg[k] for k in neg if k != "compile_invocations"},
        "proven_hashed_input": proven,
    }
    # keep compile logs in per-probe result.json; measurements stores analysis
    (EV / "measurements.json").write_text(json.dumps(meas, indent=2) + "\n", encoding="utf-8")
    (EV / "probes" / "analysis.json").write_text(json.dumps(analysis, indent=2) + "\n", encoding="utf-8")
    print(json.dumps({"A_ok": analysis["A_ok"], "B_ok": analysis["B_ok"], "NEG_ok": analysis["NEG_ok"], "A_vs_B_flags_equal": analysis["A_vs_B_flags_equal"], "A_B_hashed_norm_equal": analysis["A_B_hashed_norm_equal"], "negative_changes": analysis["negative_outputdir_changes_flags"], "A_rc": a["returncode"], "B_rc": b["returncode"], "NEG_rc": neg["returncode"], "A_err": a["stderr_tail"][-800:], "approach": analysis["approach"]}, indent=2))
    return 0 if analysis["A_ok"] and analysis["B_ok"] else 1


if __name__ == "__main__":
    sys.exit(main())
