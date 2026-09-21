#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Failing-first / positive tests for Revision 43 build/include materialization.

ghc-internal HsCpp class (032000Z falsifier): configure-generated headers under
``$out/.../build/include`` must be copied into the SHADOW ``-I`` tree. Rev42
left ``include_dir`` shadows empty; Rev43 bounds materialization to
``.../build/include`` only (not arbitrary $out trees).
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
EV032 = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T032000Z-0020-rev42-first-realization-standing-auth"
)
FORENSICS = ROOT / ".cache/forensics/rev42-first-032000Z/qr3aa9a41-incomplete"
LBI = EV0145 / "captures" / "lbi-ghc-prim.argv.txt"
BASE_OUT = "/nix/store/1jsdhs6s2wzq7ip8j4qc8ka66ahh39vy-ghc-jvm-native-oracle-9.14"
# Wire-19 check out: input-addressed vpfkzw57 was GC'd (unrooted). Reimported
# from .cache/forensics/wire-19 as CA path (same NAR sha256:095gbjnd…).
CHECK_OUT = "/nix/store/3fmn626jl2bian7vdbn1l69nmmvcw07r-ghc-jvm-native-oracle-9.14"
GHC = Path(BASE_OUT) / "bin" / "ghc"
INCLUDE_REL = (
    "stage2/build/host/aarch64-apple-darwin/ghc-internal-9.1400.0/build/include"
)
REV43_SHA = (
    "d0919f64ecab63599c5f574532e37aa8f39e6638243bf89d0b1978dcb5a77cf3"
)
# 2026-09-03 review-646 P1-1: REV43_SHA pins nix/optp_out_stable.py as of
# commit 8fba538 (Rev43 build/include materialize). The live file has since
# moved forward through legitimate revisions, so it no longer matches
# REV43_SHA -- expected, not a regression. Re-anchored to the immutable
# frozen copy of that exact commit. Regression coverage is the behavioral
# materialize assertions below, which load HELPER (the live file) in
# setUpClass. See the characterization sibling and
# oracle/0001/evidence/2026-09-02T073000Z-0020-host-link-order-serial-jobs/TEST-REPAIR.md.
REV43_LIVE_AT_8FBA538 = ROOT / (
    "oracle/0001/evidence/2026-09-02T073000Z-0020-host-link-order-serial-jobs/"
    "frozen-snapshots/optp_out_stable_at_8fba538.py"
)
FP_RE = re.compile(r"flags:\s*fingerprint:\s*(\S+)")
SHADOW = ".p-det-optp-out-stable"
WIRE19_DUMMY = {
    "base": "d5aff65cbc0bec99e0c427408e493e15",
    "check": "ad5e2fcd4a885e8dd6d8f3d6b5661d54",
}


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load(path: Path = HELPER):
    spec = importlib.util.spec_from_file_location("optp_rev43_" + path.stem, path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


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


def _copy_forensics_include(out: Path) -> Path:
    src = FORENSICS / INCLUDE_REL
    if not src.is_dir():
        raise unittest.SkipTest("032000Z forensics include dir not preserved")
    dest = out / INCLUDE_REL
    shutil.copytree(src, dest)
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


class Rev43BuildIncludeMaterialize060000ZTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        # Always load the live helper. Behavioral tests below exercise current
        # production materialize, not the frozen 8fba538 snapshot.
        cls.mod = _load()

    def test_frozen_snapshot_is_rev43(self) -> None:
        # Re-anchored (2026-09-03 review-646 P1-1). Original:
        #     if _sha256(HELPER) != REV43_SHA:
        #         raise unittest.SkipTest("Rev43 helper not wired")
        #     self.assertEqual(_sha256(HELPER), REV43_SHA)
        # That skip fired once the live helper moved past 8fba538, so make
        # check invoked this module, skipped the class, and stayed green
        # while covering nothing. Historical SHA is pinned to the frozen
        # snapshot. self.mod is still loaded from HELPER (live) in
        # setUpClass; behavioral materialize assertions keep exercising
        # current production code.
        frozen_sha = hashlib.sha256(REV43_LIVE_AT_8FBA538.read_bytes()).hexdigest()
        self.assertEqual(frozen_sha, REV43_SHA)

    def test_forensics_build_include_has_hsbase_and_event_config(self) -> None:
        inc = _copy_forensics_include(Path(tempfile.mkdtemp(prefix="rev43-hdr-")))
        self.addCleanup(shutil.rmtree, inc.parents[2], True)
        for name in ("HsBaseConfig.h", "EventConfig.h"):
            self.assertTrue((inc / name).is_file())

    def test_build_include_shadow_materializes_exact_header_bytes(self) -> None:
        with tempfile.TemporaryDirectory(prefix="rev43-exact-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            (cwd / "M.hs").write_text("module M where\n", encoding="utf-8")
            inc = _copy_forensics_include(out)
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
            for name in ("HsBaseConfig.h", "EventConfig.h", "HsIntegerGmp.h"):
                self.assertEqual(
                    (shadow / name).read_bytes(),
                    (inc / name).read_bytes(),
                )

    def test_build_include_nested_subdir_headers_are_copied(self) -> None:
        """Live helper walks nested headers (L1 134500Z os.walk).

        Original Rev43-flat assertion, preserved below as a comment
        (not as an executable assertion):
            self.assertFalse((shadow / "nested" / "extra.h").exists())
        That bound was true of 8fba538 (flat iterdir) and became false when
        materialize_include_tree started recursing. This module now exercises
        the live helper, so nested regular .h files must appear in SHADOW.
        """
        with tempfile.TemporaryDirectory(prefix="rev43-nest-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            (cwd / "M.hs").write_text("module M where\n", encoding="utf-8")
            inc = _copy_forensics_include(out)
            nested = inc / "nested"
            nested.mkdir()
            (nested / "extra.h").write_text("/* nested */\n", encoding="utf-8")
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
            # review-646 P1 follow-up (Fable P3-1): without this guard the
            # assertion below can pass vacuously. _i_shadow_paths does
            # cwd / argv[i+1], and Path(cwd) / "/abs" == "/abs", so if the
            # helper ever stopped rewriting the build/include -I, the
            # predicate would select the SOURCE dir -- which also holds the
            # nested/extra.h this test just wrote. Pin that the selected
            # path really is the shadow.
            self.assertTrue(str(shadow).startswith(str(cwd / SHADOW)))
            self.assertTrue((shadow / "nested" / "extra.h").is_file())
            self.assertEqual(
                (shadow / "nested" / "extra.h").read_bytes(),
                b"/* nested */\n",
            )

    def test_non_out_include_paths_unchanged(self) -> None:
        with tempfile.TemporaryDirectory(prefix="rev43-nonout-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            (cwd / "M.hs").write_text("module M where\n", encoding="utf-8")
            ext = td_p / "external-include"
            ext.mkdir()
            (ext / "foo.h").write_text("/* ext */\n", encoding="utf-8")
            argv, _ = _stabilize(
                self.mod,
                _library_argv(str(ext), str(out / "build")),
                str(out),
                str(cwd),
            )
            self.assertIn(str(ext), argv)

    def test_autogen_and_build_include_roles_remain_distinct(self) -> None:
        with tempfile.TemporaryDirectory(prefix="rev43-roles-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            (cwd / "M.hs").write_text("module M where\n", encoding="utf-8")
            auto = out / "pkg/build/autogen"
            auto.mkdir(parents=True)
            (auto / "cabal_macros.h").write_text("/* auto */\n", encoding="utf-8")
            inc = out / "pkg/build/include"
            inc.mkdir(parents=True)
            (inc / "HsBaseConfig.h").write_text("/* cfg */\n", encoding="utf-8")
            argv, _ = _stabilize(
                self.mod,
                _library_argv(str(inc), str(out / "pkg/build"))
                + ["-I", str(auto)],
                str(out),
                str(cwd),
            )
            i_vals = [argv[i + 1] for i, a in enumerate(argv) if a == "-I"]
            self.assertEqual(len(i_vals), 2)
            shadows = [cwd / v for v in i_vals]
            self.assertTrue(all(str(s).startswith(str(cwd / SHADOW)) for s in shadows))
            self.assertNotEqual(shadows[0], shadows[1])
            auto_shadow = next(s for s in shadows if (s / "cabal_macros.h").is_file())
            inc_shadow = next(s for s in shadows if (s / "HsBaseConfig.h").is_file())
            self.assertTrue((auto_shadow / "cabal_macros.h").is_file())
            self.assertTrue((inc_shadow / "HsBaseConfig.h").is_file())

    def test_hi_o_build_products_not_imported_as_include_headers(self) -> None:
        with tempfile.TemporaryDirectory(prefix="rev43-noobj-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            (cwd / "M.hs").write_text("module M where\n", encoding="utf-8")
            inc = out / INCLUDE_REL
            inc.mkdir(parents=True)
            (inc / "HsBaseConfig.h").write_text("/* ok */\n", encoding="utf-8")
            for junk in ("Foo.hi", "Foo.o", "Foo.dyn_hi", "Foo.dyn_o", "lib.a"):
                (inc / junk).write_bytes(b"\x00\x01")
            argv, _ = _stabilize(
                self.mod,
                _library_argv(str(inc), str(out / "pkg/build")),
                str(out),
                str(cwd),
            )
            shadow = next(s for s in _i_shadow_paths(argv, cwd) if (s / "HsBaseConfig.h").is_file())
            for junk in ("Foo.hi", "Foo.o", "Foo.dyn_hi", "Foo.dyn_o", "lib.a"):
                self.assertFalse((shadow / junk).exists())

    def test_stale_destination_idempotent_on_repeat_invocation(self) -> None:
        with tempfile.TemporaryDirectory(prefix="rev43-stale-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            (cwd / "M.hs").write_text("module M where\n", encoding="utf-8")
            inc = out / INCLUDE_REL
            inc.mkdir(parents=True)
            (inc / "HsBaseConfig.h").write_text("/* v1 */\n", encoding="utf-8")
            user = _library_argv(str(inc), str(out / "pkg/build"))
            argv1, _ = _stabilize(self.mod, user, str(out), str(cwd))
            shadow = next(
                s for s in _i_shadow_paths(argv1, cwd) if (s / "HsBaseConfig.h").is_file()
            )
            self.assertIn(b"v1", (shadow / "HsBaseConfig.h").read_bytes())
            _stabilize(self.mod, user, str(out), str(cwd))
            self.assertIn(b"v1", (shadow / "HsBaseConfig.h").read_bytes())

    def test_stale_destination_different_bytes_raises(self) -> None:
        with tempfile.TemporaryDirectory(prefix="rev43-stale-err-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            (cwd / "M.hs").write_text("module M where\n", encoding="utf-8")
            inc = out / INCLUDE_REL
            inc.mkdir(parents=True)
            (inc / "HsBaseConfig.h").write_text("/* v1 */\n", encoding="utf-8")
            user = _library_argv(str(inc), str(out / "pkg/build"))
            _stabilize(self.mod, user, str(out), str(cwd))
            (inc / "HsBaseConfig.h").write_text("/* v2 */\n", encoding="utf-8")
            with self.assertRaises(self.mod.OptPOutStableError):
                _stabilize(self.mod, user, str(out), str(cwd))

    def test_readonly_source_cwd_uses_writable_shadow_base(self) -> None:
        td_p = Path(tempfile.mkdtemp(prefix="rev43-ro-"))
        self.addCleanup(shutil.rmtree, td_p, True)
        out = td_p / "out"
        src = td_p / "ro-src"
        src.mkdir()
        (src / "M.hs").write_text("module M where\n", encoding="utf-8")
        os.chmod(src, 0o555)
        self.addCleanup(os.chmod, src, 0o755)
        inc = _copy_forensics_include(out)
        tr = _transform_library(self.mod, out, src, str(inc))
        self.assertIsNotNone(tr.exec_cwd)
        shadow = next(
            s
            for s in _i_shadow_paths(tr.argv, Path(tr.exec_cwd or src))
            if (s / "HsBaseConfig.h").is_file()
        )
        self.assertTrue((shadow / "HsBaseConfig.h").is_file())

    def test_response_file_expansion_preserves_materialized_include(self) -> None:
        with tempfile.TemporaryDirectory(prefix="rev43-rsp-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            (cwd / "M.hs").write_text("module M where\n", encoding="utf-8")
            auto = out / "build/autogen"
            auto.mkdir(parents=True)
            (auto / "cabal_macros.h").write_text("/* m */\n", encoding="utf-8")
            inc = _copy_forensics_include(out)
            rsp = cwd / "args.rsp"
            rsp.write_text(
                "\n".join(
                    [
                        "--make",
                        "M",
                        "-fbuilding-cabal-package",
                        "-XHaskell2010",
                        "-hide-all-packages",
                        f"-outputdir={out / 'build'}",
                        f"-I{inc}",
                        "-optP-include",
                        f"-optP{auto / 'cabal_macros.h'}",
                    ]
                )
                + "\n",
                encoding="utf-8",
            )
            tr = self.mod.transform(["@" + str(rsp)], str(out), str(cwd))
            shadow = next(
                s
                for s in _i_shadow_paths(tr.argv, Path(tr.exec_cwd or cwd))
                if (s / "HsBaseConfig.h").is_file()
            )
            self.assertTrue((shadow / "HsBaseConfig.h").is_file())

    def test_concurrent_invocations_do_not_collide(self) -> None:
        errors: list[str] = []

        def worker(n: int) -> None:
            try:
                with tempfile.TemporaryDirectory(prefix=f"rev43-conc-{n}-") as td:
                    td_p = Path(td)
                    out = td_p / "out"
                    cwd = td_p / "cwd"
                    cwd.mkdir()
                    (cwd / "M.hs").write_text("module M where\n", encoding="utf-8")
                    inc = out / f"pkg{n}/build/include"
                    inc.mkdir(parents=True)
                    (inc / "HsBaseConfig.h").write_text(f"/* {n} */\n", encoding="utf-8")
                    argv, _ = _stabilize(
                        self.mod,
                        _library_argv(str(inc), str(out / f"pkg{n}/build")),
                        str(out),
                        str(cwd),
                    )
                    shadow = next(
                        s
                        for s in _i_shadow_paths(argv, cwd)
                        if (s / "HsBaseConfig.h").is_file()
                    )
                    assert (shadow / "HsBaseConfig.h").read_text() == f"/* {n} */\n"
            except Exception as exc:  # noqa: BLE001
                errors.append(f"{n}:{exc}")

        threads = [threading.Thread(target=worker, args=(i,)) for i in range(4)]
        for t in threads:
            t.start()
        for t in threads:
            t.join()
        self.assertEqual(errors, [])

    def test_copyback_still_delivers_outdir_artifacts(self) -> None:
        with tempfile.TemporaryDirectory(prefix="rev43-cb-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            inc = out / "build/include"
            inc.mkdir(parents=True)
            (inc / "HsBaseConfig.h").write_text("/* cfg */\n", encoding="utf-8")
            tr = _transform_library(self.mod, out, cwd, str(inc))
            self.assertTrue(tr.copyback)
            outdir = next(
                tr.argv[i + 1] for i, a in enumerate(tr.argv) if a == "-outputdir"
            )
            self.assertTrue(outdir.startswith(SHADOW + "/"))

    def test_no_out_optp_hsc2hs_branch_not_stabilized(self) -> None:
        with tempfile.TemporaryDirectory(prefix="rev43-no-out-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            odir = out / "tmp"
            odir.mkdir(parents=True)
            inc = out / "build/include"
            inc.mkdir(parents=True)
            (inc / "HsBaseConfig.h").write_text("/* x */\n", encoding="utf-8")
            user = ["-c", "cbits/utils.c", "-odir", str(odir), "-I" + str(inc)]
            tr = self.mod.transform(user, str(out), str(cwd))
            self.assertEqual(tr.copyback, [])
            odir_val = next(tr.argv[i + 1] for i, a in enumerate(tr.argv) if a == "-odir")
            self.assertTrue(odir_val.startswith(str(out)))
            i_token = next(a for a in tr.argv if a.startswith("-I"))
            self.assertTrue(i_token.endswith(str(inc)))

    @unittest.skipUnless(GHC.is_file(), "wire-18 ghc not in store")
    def test_dummy_two_output_flags_fingerprint_remains_equal(self) -> None:
        if not Path(CHECK_OUT).is_dir():
            self.skipTest(
                "wire-18 check oracle not in store "
                f"(CHECK_OUT={CHECK_OUT}; GATE attempt 3)"
            )
        if not LBI.is_file():
            self.skipTest("014500Z LBI argv capture missing")
        macros = Path(BASE_OUT) / _macros_rel()
        if not macros.is_file():
            self.skipTest("baseline macros missing")
        lbi = [ln for ln in LBI.read_text().splitlines() if ln != ""]
        fps: list[str] = []
        with tempfile.TemporaryDirectory(prefix="rev43-dummy-") as td:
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

    def test_032000Z_measurements_reference_forensics_paths(self) -> None:
        m = json.loads((EV032 / "measurements.json").read_text(encoding="utf-8"))
        self.assertTrue(m["failure"]["headers_present_under_build_include"])
        self.assertIn("HsBaseConfig.h", m["failure"]["headers_paths"][0])


if __name__ == "__main__":
    unittest.main()
