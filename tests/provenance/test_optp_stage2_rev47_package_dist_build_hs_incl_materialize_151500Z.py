#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Failing-first / positive tests for Revision 47 package dist build/ *.hs-incl.

140000Z falsifier: host:ghc-9.14 HsCpp missing primop ``*.hs-incl`` on the same
six-part ``stage2/build/<role>/<platform>/<package>/build`` topology Rev46 already
matches. Rev47 extends the specialized materializer to top-level regular
``*.hs-incl`` alongside ``.h`` without broadening topology or naming only the
three observed primop files.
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
import threading
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
HELPER = ROOT / "nix/optp_out_stable.py"
EV0145 = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T014500Z-0020-wire19-flags-fp-wrapper-boundary-replay"
)
FORENSICS = ROOT / ".cache/forensics/rev46-first-140000Z/8a2v95l9-incomplete"
LBI = EV0145 / "captures" / "lbi-ghc-prim.argv.txt"
BASE_OUT = "/nix/store/1jsdhs6s2wzq7ip8j4qc8ka66ahh39vy-ghc-jvm-native-oracle-9.14"
# Wire-19 check out: input-addressed vpfkzw57 was GC'd (unrooted). Reimported
# from .cache/forensics/wire-19 as CA path (same NAR sha256:095gbjnd…).
CHECK_OUT = "/nix/store/3fmn626jl2bian7vdbn1l69nmmvcw07r-ghc-jvm-native-oracle-9.14"
GHC = Path(BASE_OUT) / "bin" / "ghc"
GHC_BUILD_REL = "stage2/build/host/aarch64-apple-darwin/ghc-9.14/build"
DIR_BUILD_REL = (
    "stage2/build/host/aarch64-apple-darwin/directory-1.3.10.0/build"
)
BUILD_BUILD_REL = (
    "stage2/build/build/aarch64-apple-darwin/directory-1.3.10.0-abc/build"
)
SRC_INCLUDE_REL = "stage2/src/time-1.15/lib/include"
BLD_INCLUDE_REL = (
    "stage2/build/host/aarch64-apple-darwin/time-1.15/build/lib/include"
)
BUILD_INCLUDE_REL = (
    "stage2/build/host/aarch64-apple-darwin/ghc-internal-9.1400.0/build/include"
)
REV46_SHA = (
    "645e0eefe03a22df75d8ef6583b1a8ef55dd98fefcae49edb7ff1daff15d2da1"
)
REV46_HEAD = "6dd6635"
REV47_SHA = (
    "799e680d719969ffcfbc979e075cfb0ffe11d5a5e554bc4e8237b2cf209d97d6"
)
HEADER_SHA = (
    "8637973883d8c8288c3926ea77536a7a7ca5209aeccd0f076f05e2e1779857d8"
)
PRIMOP_SHA = {
    "primop-vector-uniques.hs-incl": (
        "fecedaed773d5f2a57852a2eaeb46003bcba01990aefa3690b08209e83250287"
    ),
    "primop-data-decl.hs-incl": (
        "d9490cec4846bc28f4cf91cef6a1ea0a14a38048bb21a9af1310560af553ff54"
    ),
    "primop-vector-tys-exports.hs-incl": (
        "fcd058ec6dd84ff9e5f055330d963f343fe4a6bf19eccfe2ee94f91a862247cf"
    ),
}
FP_RE = re.compile(r"flags:\s*fingerprint:\s*(\S+)")
SHADOW = ".p-det-optp-out-stable"
WIRE19_DUMMY = {
    "base": "d5aff65cbc0bec99e0c427408e493e15",
    "check": "ad5e2fcd4a885e8dd6d8f3d6b5661d54",
}


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load(path: Path = HELPER):
    spec = importlib.util.spec_from_file_location("optp_rev47_" + path.stem, path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _load_rev46(tmp: Path) -> object:
    proc = subprocess.run(
        ["git", "show", f"{REV46_HEAD}:nix/optp_out_stable.py"],
        cwd=ROOT,
        check=True,
        capture_output=True,
    )
    path = tmp / "optp_out_stable_rev46.py"
    path.write_bytes(proc.stdout)
    return _load(path)


def _strip_env() -> dict[str, str]:
    return {
        k: v
        for k, v in os.environ.items()
        if not any(
            x in k.upper()
            for x in ("KEY", "TOKEN", "SECRET", "PASSWORD", "CREDENTIAL", "SSH_AUTH")
        )
    }


def _iface_fp(hi: Path) -> str | None:
    p = subprocess.run(
        [str(GHC), "--show-iface", str(hi)],
        capture_output=True,
        text=True,
        timeout=60,
        check=False,
        env=_strip_env(),
    )
    m = FP_RE.search(p.stdout)
    return m.group(1) if m else None


def _macros_rel() -> str:
    return (
        "stage2/build/host/aarch64-apple-darwin/ghc-prim-0.13.1/"
        "build/autogen/cabal_macros.h"
    )


def _stage_rel() -> str:
    return "stage2/build/host/aarch64-apple-darwin/ghc-prim-0.13.1/build"


def _materialize_out_tree(out_root: Path, macros_src: Path) -> None:
    rel = _macros_rel()
    dest = out_root / rel
    dest.parent.mkdir(parents=True, exist_ok=True)
    shutil.copy2(macros_src, dest)
    (out_root / _stage_rel() / "global-autogen").mkdir(parents=True, exist_ok=True)
    (out_root / _stage_rel() / "autogen").mkdir(parents=True, exist_ok=True)
    if not (out_root / _stage_rel() / "autogen" / "cabal_macros.h").is_file():
        shutil.copy2(macros_src, out_root / _stage_rel() / "autogen" / "cabal_macros.h")


def _remap(argv: list[str], old: str, new: str) -> list[str]:
    return [a.replace(old, new) for a in argv]


def _copy_forensics_build_root(out: Path, rel: str) -> Path:
    src = FORENSICS / rel
    if not src.is_dir():
        raise unittest.SkipTest(f"forensics {rel} not preserved")
    dest = out / rel
    dest.mkdir(parents=True, exist_ok=True)
    for item in src.iterdir():
        if item.is_file() and not item.is_symlink():
            shutil.copy2(item, dest / item.name)
    return dest


def _library_argv(include_abs: str, out_build: str) -> list[str]:
    return [
        "--make",
        "M",
        "-fbuilding-cabal-package",
        "-XHaskell2010",
        "-hide-all-packages",
        "-outputdir",
        out_build,
        "-I",
        include_abs,
    ]


def _stabilize(mod, argv: list[str], out: str, cwd: str) -> tuple[list[str], list[str]]:
    roots = mod.writable_roots(cwd, out)
    created: list[str] = []
    new_argv, _copyback, _exec = mod.stabilize_out_rooted_includes_and_outdirs(
        argv, out, cwd, [cwd], roots, created
    )
    return new_argv, created


def _i_shadow_paths(argv: list[str], cwd: Path) -> list[Path]:
    paths: list[Path] = []
    i = 0
    while i < len(argv):
        a = argv[i]
        if a == "-I" and i + 1 < len(argv):
            paths.append(cwd / argv[i + 1])
            i += 2
            continue
        if a.startswith("-I") and len(a) > 2:
            paths.append(cwd / a[2:])
            i += 1
            continue
        i += 1
    return paths


def _transform_library(mod, out: Path, cwd: Path, include_abs: str) -> object:
    (cwd / "M.hs").write_text("module M where\n", encoding="utf-8")
    auto = out / "build/autogen"
    auto.mkdir(parents=True, exist_ok=True)
    (auto / "cabal_macros.h").write_text("/* m */\n", encoding="utf-8")
    user = _library_argv(include_abs, str(out / "build"))
    user.extend(["-optP-include", "-optP" + str(auto / "cabal_macros.h")])
    return mod.transform(user, str(out), str(cwd))


class Rev47PackageDistBuildHsInclMaterialize151500ZTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.mod = _load()
        if _sha256(HELPER) != REV47_SHA:
            raise unittest.SkipTest("Rev47 helper not wired")

    def test_live_helper_is_rev47(self) -> None:
        self.assertEqual(_sha256(HELPER), REV47_SHA)
        self.assertNotEqual(_sha256(HELPER), REV46_SHA)

    def test_topology_predicate_exact_host_six_parts(self) -> None:
        self.assertTrue(
            self.mod._is_stage2_package_dist_build_suffix(GHC_BUILD_REL)
        )

    def test_topology_build_include_not_package_dist(self) -> None:
        self.assertFalse(
            self.mod._is_stage2_package_dist_build_suffix(BUILD_INCLUDE_REL)
        )

    def test_rev46_does_not_materialize_hs_incl(self) -> None:
        with tempfile.TemporaryDirectory(prefix="rev47-rev46-fail-") as td:
            rev46 = _load_rev46(Path(td))
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            inc = _copy_forensics_build_root(out, GHC_BUILD_REL)
            argv, _ = _stabilize(
                rev46,
                _library_argv(str(inc), str(inc)),
                str(out),
                str(cwd),
            )
            shadow = next(s for s in _i_shadow_paths(argv, cwd) if s.is_dir())
            self.assertFalse(list(shadow.glob("*.hs-incl")))

    def test_rev46_three_primop_hscpp_fails(self) -> None:
        clang = shutil.which("clang")
        if clang is None:
            self.skipTest("clang not available")
        with tempfile.TemporaryDirectory(prefix="rev47-rev46-cpp-") as td:
            rev46 = _load_rev46(Path(td))
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            inc = _copy_forensics_build_root(out, GHC_BUILD_REL)
            argv, _ = _stabilize(
                rev46,
                _library_argv(str(inc), str(inc)),
                str(out),
                str(cwd),
            )
            shadow = next(s for s in _i_shadow_paths(argv, cwd) if s.is_dir())
            probe = cwd / "probe.c"
            probe.write_text(
                "\n".join(
                    [
                        '#include "primop-vector-uniques.hs-incl"',
                        '#include "primop-data-decl.hs-incl"',
                        '#include "primop-vector-tys-exports.hs-incl"',
                        "",
                    ]
                ),
                encoding="utf-8",
            )
            proc = subprocess.run(
                [clang, "-E", "-I", str(shadow), str(probe)],
                capture_output=True,
                text=True,
                check=False,
            )
            self.assertNotEqual(proc.returncode, 0)

    def test_all_twenty_hs_incl_materialized_exact_bytes(self) -> None:
        with tempfile.TemporaryDirectory(prefix="rev47-all20-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            inc = _copy_forensics_build_root(out, GHC_BUILD_REL)
            real_hs_incl = sorted(inc.glob("*.hs-incl"))
            self.assertGreaterEqual(len(real_hs_incl), 20)
            argv, _ = _stabilize(
                self.mod,
                _library_argv(str(inc), str(inc)),
                str(out),
                str(cwd),
            )
            shadow = next(
                s
                for s in _i_shadow_paths(argv, cwd)
                if list(s.glob("*.hs-incl"))
            )
            for src in real_hs_incl:
                dest = shadow / src.name
                self.assertTrue(dest.is_file(), src.name)
                self.assertEqual(dest.read_bytes(), src.read_bytes())
                self.assertEqual(_sha256(dest), _sha256(src))

    def test_three_primop_hscpp_succeeds(self) -> None:
        clang = shutil.which("clang")
        if clang is None:
            self.skipTest("clang not available")
        with tempfile.TemporaryDirectory(prefix="rev47-cpp-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            inc = _copy_forensics_build_root(out, GHC_BUILD_REL)
            argv, _ = _stabilize(
                self.mod,
                _library_argv(str(inc), str(inc)),
                str(out),
                str(cwd),
            )
            shadow = next(
                s
                for s in _i_shadow_paths(argv, cwd)
                if (s / "primop-vector-uniques.hs-incl").is_file()
            )
            for name, sha in PRIMOP_SHA.items():
                self.assertEqual(_sha256(shadow / name), sha)
            probe = cwd / "probe.c"
            probe.write_text(
                "\n".join(
                    [
                        '#include "primop-vector-uniques.hs-incl"',
                        '#include "primop-data-decl.hs-incl"',
                        '#include "primop-vector-tys-exports.hs-incl"',
                        "",
                    ]
                ),
                encoding="utf-8",
            )
            proc = subprocess.run(
                [clang, "-E", "-I", str(shadow), str(probe)],
                capture_output=True,
                text=True,
                check=False,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)

    def test_h_behavior_retained_hsdirectoryconfig(self) -> None:
        with tempfile.TemporaryDirectory(prefix="rev47-h-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            inc = _copy_forensics_build_root(out, DIR_BUILD_REL)
            argv, _ = _stabilize(
                self.mod,
                _library_argv(str(inc), str(inc)),
                str(out),
                str(cwd),
            )
            shadow = next(
                s
                for s in _i_shadow_paths(argv, cwd)
                if (s / "HsDirectoryConfig.h").is_file()
            )
            self.assertEqual(_sha256(shadow / "HsDirectoryConfig.h"), HEADER_SHA)

    def test_rejected_suffixes_not_copied(self) -> None:
        with tempfile.TemporaryDirectory(prefix="rev47-filter-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            (cwd / "M.hs").write_text("module M where\n", encoding="utf-8")
            inc = out / GHC_BUILD_REL
            inc.mkdir(parents=True)
            (inc / "primop-data-decl.hs-incl").write_text("ok\n", encoding="utf-8")
            for junk in (
                "probe.hs",
                "bare.incl",
                "probe.c",
                "meta.json",
                "tool",
                "Foo.hi",
                "Foo.o",
            ):
                (inc / junk).write_bytes(b"\x00\x01")
            os.chmod(inc / "tool", 0o755)
            argv, _ = _stabilize(
                self.mod,
                _library_argv(str(inc), str(inc)),
                str(out),
                str(cwd),
            )
            shadow = next(
                s
                for s in _i_shadow_paths(argv, cwd)
                if (s / "primop-data-decl.hs-incl").is_file()
            )
            for junk in (
                "probe.hs",
                "bare.incl",
                "probe.c",
                "meta.json",
                "tool",
                "Foo.hi",
                "Foo.o",
            ):
                self.assertFalse((shadow / junk).exists())

    def test_nested_hs_incl_not_copied(self) -> None:
        with tempfile.TemporaryDirectory(prefix="rev47-nest-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            inc = out / GHC_BUILD_REL
            inc.mkdir(parents=True)
            (inc / "primop-data-decl.hs-incl").write_text("top\n", encoding="utf-8")
            nested = inc / "GHC"
            nested.mkdir()
            (nested / "nested.hs-incl").write_text("nested\n", encoding="utf-8")
            argv, _ = _stabilize(
                self.mod,
                _library_argv(str(inc), str(inc)),
                str(out),
                str(cwd),
            )
            shadow = next(
                s
                for s in _i_shadow_paths(argv, cwd)
                if (s / "primop-data-decl.hs-incl").is_file()
            )
            self.assertFalse((shadow / "GHC").exists())

    def test_symlink_hs_incl_escape_not_followed(self) -> None:
        with tempfile.TemporaryDirectory(prefix="rev47-symlink-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            secret = td_p / "secret.hs-incl"
            secret.write_text("secret\n", encoding="utf-8")
            inc = out / GHC_BUILD_REL
            inc.mkdir(parents=True)
            (inc / "primop-data-decl.hs-incl").write_text("ok\n", encoding="utf-8")
            (inc / "escape.hs-incl").symlink_to(secret)
            argv, _ = _stabilize(
                self.mod,
                _library_argv(str(inc), str(inc)),
                str(out),
                str(cwd),
            )
            shadow = next(
                s
                for s in _i_shadow_paths(argv, cwd)
                if (s / "primop-data-decl.hs-incl").is_file()
            )
            self.assertFalse((shadow / "escape.hs-incl").exists())

    def test_i_outputdir_alias_materializes_hs_incl(self) -> None:
        with tempfile.TemporaryDirectory(prefix="rev47-alias-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            inc = _copy_forensics_build_root(out, GHC_BUILD_REL)
            argv, _ = _stabilize(
                self.mod,
                _library_argv(str(inc), str(inc)),
                str(out),
                str(cwd),
            )
            shadow = next(
                s
                for s in _i_shadow_paths(argv, cwd)
                if (s / "primop-data-decl.hs-incl").is_file()
            )
            self.assertTrue((shadow / "primop-vector-uniques.hs-incl").is_file())

    def test_stale_idempotent_and_conflict_raises(self) -> None:
        with tempfile.TemporaryDirectory(prefix="rev47-stale-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            inc = out / GHC_BUILD_REL
            inc.mkdir(parents=True)
            (inc / "primop-data-decl.hs-incl").write_text("v1\n", encoding="utf-8")
            user = _library_argv(str(inc), str(inc))
            argv1, _ = _stabilize(self.mod, user, str(out), str(cwd))
            shadow = next(
                s
                for s in _i_shadow_paths(argv1, cwd)
                if (s / "primop-data-decl.hs-incl").is_file()
            )
            _stabilize(self.mod, user, str(out), str(cwd))
            self.assertEqual(
                (shadow / "primop-data-decl.hs-incl").read_text(encoding="utf-8"),
                "v1\n",
            )
            (inc / "primop-data-decl.hs-incl").write_text("v2\n", encoding="utf-8")
            with self.assertRaises(self.mod.OptPOutStableError):
                _stabilize(self.mod, user, str(out), str(cwd))

    def test_build_include_rev43_class_unchanged(self) -> None:
        with tempfile.TemporaryDirectory(prefix="rev47-bi-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            inc = out / BUILD_INCLUDE_REL
            inc.mkdir(parents=True)
            (inc / "HsBaseConfig.h").write_text("/* cfg */\n", encoding="utf-8")
            argv, _ = _stabilize(
                self.mod,
                _library_argv(str(inc), str(out / "pkg/build")),
                str(out),
                str(cwd),
            )
            shadow = next(
                s
                for s in _i_shadow_paths(argv, cwd)
                if (s / "HsBaseConfig.h").is_file()
            )
            self.assertTrue((shadow / "HsBaseConfig.h").is_file())
            self.assertFalse(list(shadow.glob("*.hs-incl")))

    def test_stage2_src_lib_include_rev45_class_unchanged(self) -> None:
        src = FORENSICS / SRC_INCLUDE_REL
        if not src.is_dir():
            self.skipTest("forensics stage2/src lib/include missing")
        with tempfile.TemporaryDirectory(prefix="rev47-src-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            inc = out / SRC_INCLUDE_REL
            shutil.copytree(src, inc)
            argv, _ = _stabilize(
                self.mod,
                _library_argv(str(inc), str(out / "pkg/build")),
                str(out),
                str(cwd),
            )
            shadow = next(
                s for s in _i_shadow_paths(argv, cwd) if (s / "HsTime.h").is_file()
            )
            self.assertTrue((shadow / "HsTime.h").is_file())

    def test_response_file_preserves_hs_incl(self) -> None:
        with tempfile.TemporaryDirectory(prefix="rev47-rsp-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            inc = _copy_forensics_build_root(out, GHC_BUILD_REL)
            rsp = cwd / "args.rsp"
            rsp.write_text(
                f"--make\nM\n-outputdir={inc}\n-I{inc}\n",
                encoding="utf-8",
            )
            tr = self.mod.transform(["@" + str(rsp)], str(out), str(cwd))
            shadow = next(
                s
                for s in _i_shadow_paths(tr.argv, Path(tr.exec_cwd or cwd))
                if (s / "primop-data-decl.hs-incl").is_file()
            )
            self.assertTrue((shadow / "primop-vector-uniques.hs-incl").is_file())

    def test_concurrent_distinct_packages(self) -> None:
        errors: list[str] = []

        def worker(n: int) -> None:
            try:
                with tempfile.TemporaryDirectory(prefix=f"rev47-conc-{n}-") as td:
                    td_p = Path(td)
                    out = td_p / "out"
                    cwd = td_p / "cwd"
                    cwd.mkdir()
                    rel = f"stage2/build/host/aarch64-apple-darwin/pkg{n}-1.0/build"
                    inc = out / rel
                    inc.mkdir(parents=True)
                    (inc / f"gen{n}.hs-incl").write_text(f"/* {n} */\n", encoding="utf-8")
                    argv, _ = _stabilize(
                        self.mod,
                        _library_argv(str(inc), str(inc)),
                        str(out),
                        str(cwd),
                    )
                    shadow = next(
                        s
                        for s in _i_shadow_paths(argv, cwd)
                        if (s / f"gen{n}.hs-incl").is_file()
                    )
                    assert (shadow / f"gen{n}.hs-incl").read_text() == f"/* {n} */\n"
            except Exception as exc:  # noqa: BLE001
                errors.append(f"{n}:{exc}")

        threads = [threading.Thread(target=worker, args=(i,)) for i in range(4)]
        for t in threads:
            t.start()
        for t in threads:
            t.join()
        self.assertEqual(errors, [])

    def test_no_out_hsc2hs_branch_not_stabilized(self) -> None:
        with tempfile.TemporaryDirectory(prefix="rev47-no-out-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            odir = out / "tmp"
            odir.mkdir(parents=True)
            inc = out / GHC_BUILD_REL
            inc.mkdir(parents=True)
            (inc / "primop-data-decl.hs-incl").write_text("x\n", encoding="utf-8")
            user = ["-c", "cbits/utils.c", "-odir", str(odir), "-I" + str(inc)]
            tr = self.mod.transform(user, str(out), str(cwd))
            self.assertEqual(tr.copyback, [])
            i_token = next(a for a in tr.argv if a.startswith("-I"))
            self.assertTrue(i_token.endswith(str(inc)))

    @unittest.skipUnless(GHC.is_file(), "wire-18 ghc not in store")
    def test_dummy_two_output_flags_fingerprint_remains_equal(self) -> None:
        if not LBI.is_file():
            self.skipTest("014500Z LBI argv capture missing")
        lbi = [ln for ln in LBI.read_text().splitlines() if ln != ""]
        macros = Path(BASE_OUT) / _macros_rel()
        if not macros.is_file():
            self.skipTest("baseline macros missing")
        fps: list[str] = []
        with tempfile.TemporaryDirectory(prefix="rev47-dummy-") as td:
            td_p = Path(td)
            for label in ("base", "check"):
                store_out = BASE_OUT if label == "base" else CHECK_OUT
                out_root = td_p / label / "out"
                _materialize_out_tree(out_root, macros)
                cwd = td_p / label / "cwd"
                cwd.mkdir(parents=True)
                (cwd / "Dummy.hs").write_text(
                    "{-# LANGUAGE NoImplicitPrelude #-}\nmodule Dummy where\n",
                    encoding="utf-8",
                )
                lbi2 = _remap(lbi, BASE_OUT, str(out_root))
                lbi3: list[str] = []
                i = 0
                while i < len(lbi2):
                    a = lbi2[i]
                    if a == "-package-db" and i + 1 < len(lbi2):
                        lbi3.extend(
                            [
                                a,
                                store_out
                                + "/cabal-store/stage2/host/aarch64-apple-darwin/package.conf.d",
                            ]
                        )
                        i += 2
                        continue
                    lbi3.append(lbi2[i])
                    i += 1
                user = ["--make", "Dummy", *lbi3]
                created: list[str] = []
                final, _, exec_cwd = self.mod.ghc_argv_after_transform(
                    user,
                    str(out_root),
                    str(cwd),
                    had_response_file=False,
                    created=created,
                )
                run_cwd = exec_cwd or str(cwd)
                proc = subprocess.run(
                    [str(GHC), *final],
                    cwd=run_cwd,
                    env=_strip_env(),
                    capture_output=True,
                    text=True,
                    timeout=120,
                    check=False,
                )
                self.assertEqual(proc.returncode, 0, proc.stderr[-1500:])
                self.mod.copy_back_output_artifacts(
                    getattr(self.mod.ghc_argv_after_transform, "last_copyback", [])
                )
                hi = out_root / _stage_rel() / "Dummy.hi"
                self.assertTrue(hi.is_file(), proc.stderr)
                fp = _iface_fp(hi)
                self.assertIsNotNone(fp)
                fps.append(fp)
        self.assertEqual(fps[0], fps[1])
        self.assertNotEqual(fps[0], WIRE19_DUMMY["check"])


if __name__ == "__main__":
    unittest.main()
