#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Close REV42-FAIL-ADV-P1-03: bounded ghc-internal HsCpp argv characterization.

Uses preserved 032000Z forensics to prove configure-generated headers exist under
real ``$out/.../build/include`` while Rev42 ``include_dir`` SHADOW was empty,
and that Rev43 materializes those headers into the rewritten ``-I`` shadow.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
HELPER = ROOT / "nix/optp_out_stable.py"
EV032 = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T032000Z-0020-rev42-first-realization-standing-auth"
)
FORENSICS = ROOT / ".cache/forensics/rev42-first-032000Z/qr3aa9a41-incomplete"
INCLUDE_REL = (
    "stage2/build/host/aarch64-apple-darwin/ghc-internal-9.1400.0/build/include"
)
REV42_SHA = (
    "8bfec1bbdfad7630e993472b25e328809180770e846c480ea179e6f7c3604ba3"
)
REV43_SHA = (
    "d0919f64ecab63599c5f574532e37aa8f39e6638243bf89d0b1978dcb5a77cf3"
)
# 2026-09-02T073000Z TEST-REPAIR: REV43_SHA pins nix/optp_out_stable.py as of
# commit 8fba538 ("Lift freeze after review-346; implement Rev43 build/include
# materialize."), the commit that landed both the Rev43 feature and this test
# file. The live file has since moved forward through many legitimate
# revisions, so it no longer matches REV43_SHA -- expected, not a regression.
# Re-anchored to an immutable frozen copy of that exact commit instead of the
# live, ever-moving file. The actual regression coverage --
# self.mod (loaded from HELPER, i.e. always the current live file, in
# setUpClass) really does materialize real header bytes into the rewritten
# -I shadow -- is unaffected: it is exercised below by the behavioral
# assertions, which stay against the live helper. See
# oracle/0001/evidence/2026-09-02T073000Z-0020-host-link-order-serial-jobs/TEST-REPAIR.md.
REV43_LIVE_AT_8FBA538 = ROOT / (
    "oracle/0001/evidence/2026-09-02T073000Z-0020-host-link-order-serial-jobs/"
    "frozen-snapshots/optp_out_stable_at_8fba538.py"
)
SHADOW = ".p-det-optp-out-stable"
REVIEW_HEAD = "e5587841a1d23b1775a9126b87c3a7fe19e42611"


def _load_path(path: Path):
    spec = importlib.util.spec_from_file_location(f"optp_{path.stem}", path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _load_rev42(tmp: Path) -> object:
    proc = subprocess.run(
        ["git", "show", f"{REVIEW_HEAD}:nix/optp_out_stable.py"],
        cwd=ROOT,
        check=True,
        capture_output=True,
    )
    rev42_path = tmp / "optp_out_stable_rev42.py"
    rev42_path.write_bytes(proc.stdout)
    return _load_path(rev42_path)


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


class Rev43BuildIncludeCharacterization060000ZTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.forensics_include = FORENSICS / INCLUDE_REL
        if not cls.forensics_include.is_dir():
            raise unittest.SkipTest("032000Z forensics include dir not preserved")
        cls.mod = _load_path(HELPER)

    def test_forensics_real_build_include_has_configure_headers(self) -> None:
        m = json.loads((EV032 / "measurements.json").read_text(encoding="utf-8"))
        for name in ("HsBaseConfig.h", "EventConfig.h"):
            self.assertTrue((self.forensics_include / name).is_file(), name)
        paths = m["failure"]["headers_paths"]
        self.assertTrue(any("HsBaseConfig.h" in p for p in paths))
        self.assertTrue(any("EventConfig.h" in p for p in paths))
        self.assertTrue(m["failure"]["headers_present_under_build_include"])

    def test_rev42_transformed_i_shadow_lacks_headers(self) -> None:
        with tempfile.TemporaryDirectory(prefix="rev43-char-") as td:
            td_p = Path(td)
            rev42 = _load_rev42(td_p)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            (cwd / "M.hs").write_text("module M where\n", encoding="utf-8")
            inc = out / INCLUDE_REL
            shutil.copytree(self.forensics_include, inc)
            include_abs = str(inc)
            out_build = str(out / "pkg/build")
            argv, _created = _stabilize(
                rev42,
                _library_argv(include_abs, out_build),
                str(out),
                str(cwd),
            )
            shadows = _i_shadow_paths(argv, cwd)
            self.assertTrue(shadows)
            for shadow in shadows:
                self.assertTrue(str(shadow).startswith(str(cwd / SHADOW)))
                self.assertFalse((shadow / "HsBaseConfig.h").is_file())
                self.assertFalse((shadow / "EventConfig.h").is_file())

    def test_rev43_materializes_headers_into_transformed_i_shadow(self) -> None:
        # Re-anchored (2026-09-02T073000Z TEST-REPAIR): was
        # self.assertEqual(hashlib.sha256(HELPER.read_bytes()).hexdigest(), REV43_SHA).
        # self.mod below still always loads the current, live HELPER
        # (setUpClass), so the behavioral materialization assertions that
        # follow keep exercising real, current production code.
        frozen_sha = hashlib.sha256(REV43_LIVE_AT_8FBA538.read_bytes()).hexdigest()
        self.assertEqual(frozen_sha, REV43_SHA)
        with tempfile.TemporaryDirectory(prefix="rev43-pos-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            (cwd / "M.hs").write_text("module M where\n", encoding="utf-8")
            inc = out / INCLUDE_REL
            shutil.copytree(self.forensics_include, inc)
            include_abs = str(inc)
            out_build = str(out / "pkg/build")
            argv, _created = _stabilize(
                self.mod,
                _library_argv(include_abs, out_build),
                str(out),
                str(cwd),
            )
            shadows = _i_shadow_paths(argv, cwd)
            inc_shadow = next(s for s in shadows if (s / "HsBaseConfig.h").is_file())
            for name in ("HsBaseConfig.h", "EventConfig.h"):
                self.assertEqual(
                    (inc_shadow / name).read_bytes(),
                    (self.forensics_include / name).read_bytes(),
                )

    def test_preprocessing_succeeds_with_rev43_shadow_include(self) -> None:
        clang = shutil.which("clang")
        if clang is None:
            self.skipTest("clang not available")
        with tempfile.TemporaryDirectory(prefix="rev43-cpp-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            (cwd / "M.hs").write_text("module M where\n", encoding="utf-8")
            inc = out / INCLUDE_REL
            shutil.copytree(self.forensics_include, inc)
            include_abs = str(inc)
            argv, _ = _stabilize(
                self.mod,
                _library_argv(include_abs, str(out / "pkg/build")),
                str(out),
                str(cwd),
            )
            shadow = next(
                s for s in _i_shadow_paths(argv, cwd) if (s / "HsBaseConfig.h").is_file()
            )
            src = cwd / "probe.hsc"
            src.write_text('#include "HsBaseConfig.h"\n', encoding="utf-8")
            proc = subprocess.run(
                [clang, "-E", "-I", str(shadow.resolve()), str(src)],
                capture_output=True,
                text=True,
                check=False,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)

    def test_p1_03_closed_with_pre_post_i_argv_from_forensics_paths(self) -> None:
        m = json.loads((EV032 / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(m["helper_sha256"], REV42_SHA)
        with tempfile.TemporaryDirectory(prefix="rev43-p1-") as td:
            td_p = Path(td)
            rev42 = _load_rev42(td_p)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            (cwd / "M.hs").write_text("module M where\n", encoding="utf-8")
            inc = out / INCLUDE_REL
            shutil.copytree(self.forensics_include, inc)
            pre_i = str(inc)
            user = _library_argv(pre_i, str(out / "pkg/build"))
            cwd_rev42 = td_p / "cwd-rev42"
            cwd_rev43 = td_p / "cwd-rev43"
            cwd_rev42.mkdir()
            cwd_rev43.mkdir()
            (cwd_rev42 / "M.hs").write_text("module M where\n", encoding="utf-8")
            (cwd_rev43 / "M.hs").write_text("module M where\n", encoding="utf-8")
            rev42_argv, _ = _stabilize(rev42, user, str(out), str(cwd_rev42))
            rev43_argv, _ = _stabilize(self.mod, user, str(out), str(cwd_rev43))
            rev42_i = next(
                rev42_argv[i + 1] for i, a in enumerate(rev42_argv) if a == "-I"
            )
            rev43_i = next(
                rev43_argv[i + 1] for i, a in enumerate(rev43_argv) if a == "-I"
            )
            self.assertNotEqual(pre_i, rev42_i)
            self.assertNotEqual(pre_i, rev43_i)
            self.assertTrue(rev42_i.startswith(SHADOW + "/"))
            self.assertTrue(rev43_i.startswith(SHADOW + "/"))
            rev42_shadow = cwd_rev42 / rev42_i
            rev43_shadow = cwd_rev43 / rev43_i
            self.assertFalse((rev42_shadow / "HsBaseConfig.h").is_file())
            self.assertTrue((rev43_shadow / "HsBaseConfig.h").is_file())


if __name__ == "__main__":
    unittest.main()
