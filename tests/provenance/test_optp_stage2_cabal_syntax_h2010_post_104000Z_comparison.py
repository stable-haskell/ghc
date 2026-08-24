#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""105000Z H2010 post-104000Z comparison + diagnostic capture proposal tests."""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/optp_out_stable.py"
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T105000Z-0020-p-det-optp-stage2-cabal-syntax-h2010-post-104000Z-comparison"
)
WIRE104 = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T104000Z-0020-p-det-optp-stage2-libffi-no-out-optp-rsp-semantic-wire"
)
PREV = WIRE104 / "prev_optp_out_stable.py"
REVIEW = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T106000Z-0020-p-det-optp-stage2-cabal-syntax-h2010-post-104000Z-comparison-review"
)
INCOMPLETE = Path(
    "/nix/store/pxnbg7z82qmwviy70avjsql65yfyh8jn-ghc-jvm-native-oracle-9.14"
)
HOST = INCOMPLETE / "stage2/build/host/aarch64-apple-darwin/Cabal-syntax-3.17.0.0"
MODULES = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-22T670000Z-0020-p-det-optp-stage2-cabal-syntax-forensic/"
    "verified/module-list-140.txt"
)
HOST_LOG_SHA = (
    "9bf3ccec8f8d8cc1590d7f4afa5c3d97778d83815297340115af4064f05e54eb"
)
LIVE_SHA = (
    "2c780da1d0384297513a1b24cd1c92f260f3b106584e3855aa0e8876f493ebf3"
)
PREV_SHA = (
    "de900dd4e8a47b4e9c43e8e8df257c09bcdfc00b9c8ce13d45a92d3d79510d14"
)


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_cmp_" + path.stem, path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _mods() -> list[str]:
    return [ln.strip() for ln in MODULES.read_text().splitlines() if ln.strip()]


def _pkgdb_host() -> str:
    lines = subprocess.check_output(["strings", str(HOST / "setup-config")], text=True)
    conf = sorted(
        set(
            ln
            for ln in lines.splitlines()
            if ln.endswith("package.conf.d") and ln.startswith(str(INCOMPLETE))
        )
    )
    if not conf:
        raise unittest.SkipTest("pxnbg7z82 setup-config unavailable")
    return conf[0]


def _pxnb_forensic_argv(rsp: Path, macros: str) -> list[str]:
    bd = str(rsp.parent)
    return [
        "--make",
        "-fbuilding-cabal-package",
        "-O",
        "-outputdir",
        bd,
        "-odir",
        bd,
        "-hidir",
        bd,
        "-hiedir",
        bd,
        "-stubdir",
        bd,
        "-optP-include",
        "-optP" + macros,
        "-this-unit-id",
        "Cabal-syntax-3.17.0.0-inplace",
        "-hide-all-packages",
        "-Wmissing-home-modules",
        "-no-user-package-db",
        "-package-db",
        _pkgdb_host(),
        "-package-db",
        str(INCOMPLETE / "stage2/store/host/aarch64-apple-darwin/lib"),
        "-XHaskell2010",
        "-Wall",
        "-fno-ignore-asserts",
        "-O0",
        "@" + str(rsp),
    ]


class Post104000ZPinTests(unittest.TestCase):
    def test_measurements_pin_host_log_and_artifacts(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(m["host_log_sha256"], HOST_LOG_SHA)
        self.assertTrue(m["shadow_header_present"])
        self.assertFalse(m["ghc_rsp_present_in_incomplete_out"])
        log = WIRE104 / (
            "captured/pxnbg7z82qmwviy70avjsql65yfyh8jn-ghc-jvm-native-oracle-9.14/"
            "stage2/logs/host/aarch64-apple-darwin/Cabal-syntax-3.17.0.0"
        )
        self.assertEqual(_sha256(log), HOST_LOG_SHA)

    def test_860000Z_capture_gate_pinned(self) -> None:
        cap = ROOT / (
            "oracle/0001/evidence/"
            "2026-08-23T860000Z-0020-p-det-optp-stage2-cabal-syntax-haskell2010-probe-trace-wire/"
            "captured/cabal-syntax-optp-h2010-probe-trace-capture.txt"
        )
        text = cap.read_text(encoding="utf-8")
        self.assertIn("shadow relative path escapes cwd", text)
        self.assertIn("h2010_probe=1", text)
        self.assertIn("name=h2010_library_make", text)

    def test_790000Z_capture_gate_distinct(self) -> None:
        cap = ROOT / (
            "oracle/0001/evidence/"
            "2026-08-23T790000Z-0020-p-det-optp-stage2-cabal-syntax-path-trace-wire/"
            "captured/cabal-syntax-optp-path-trace-capture.txt"
        )
        text = cap.read_text(encoding="utf-8")
        self.assertIn("dest_root_not_writable", text)
        self.assertNotIn("h2010_probe=1", text)


class Post104000ZFailFirstTests(unittest.TestCase):
    def test_prev_helper_lacks_rsp_dispatch(self) -> None:
        self.assertEqual(_sha256(PREV), PREV_SHA)
        src = PREV.read_text(encoding="utf-8")
        self.assertNotIn("writable_rsp_root", src)
        self.assertNotIn("rsp_relative_optp", src)

    @unittest.skipUnless(INCOMPLETE.is_dir(), "pxnbg7z82 incomplete out absent")
    def test_prev_pxnb_forensic_fails_before_rsp(self) -> None:
        mod = _load(PREV)
        td = tempfile.TemporaryDirectory(prefix="pxnb-prev-")
        try:
            work = Path(td.name)
            shutil.copytree(
                HOST / "build",
                work / "build",
                ignore=lambda _d, names: [n for n in names if n == ".p-det-optp-out-stable"],
                dirs_exist_ok=True,
            )
            cwd = str(work / "build")
            macros = str(
                INCOMPLETE
                / "stage2/build/host/aarch64-apple-darwin/Cabal-syntax-3.17.0.0/build/autogen/cabal_macros.h"
            )
            rsp = Path(cwd) / "mods.rsp"
            rsp.write_text(mod.escape_args(_mods()), encoding="utf-8")
            argv = _pxnb_forensic_argv(rsp, macros)
            os.chdir(cwd)
            with self.assertRaises(mod.OptPOutStableError):
                mod.ghc_argv_after_transform(
                    argv, str(INCOMPLETE), cwd, had_response_file=True, created=[]
                )
        finally:
            os.chdir(ROOT)
            td.cleanup()

    @unittest.skipUnless(INCOMPLETE.is_dir(), "pxnbg7z82 incomplete out absent")
    def test_live_pxnb_forensic_passes_ghc_argv(self) -> None:
        mod = _load(LIVE)
        self.assertEqual(_sha256(LIVE), LIVE_SHA)
        td = tempfile.TemporaryDirectory(prefix="pxnb-live-")
        try:
            work = Path(td.name)
            shutil.copytree(
                HOST / "build",
                work / "build",
                ignore=lambda _d, names: [n for n in names if n == ".p-det-optp-out-stable"],
                dirs_exist_ok=True,
            )
            cwd = str(work / "build")
            macros = str(
                INCOMPLETE
                / "stage2/build/host/aarch64-apple-darwin/Cabal-syntax-3.17.0.0/build/autogen/cabal_macros.h"
            )
            rsp = Path(cwd) / "mods.rsp"
            rsp.write_text(mod.escape_args(_mods()), encoding="utf-8")
            argv = _pxnb_forensic_argv(rsp, macros)
            created: list[str] = []
            os.chdir(cwd)
            ghc, sds, _exec_cwd = mod.ghc_argv_after_transform(
                argv, str(INCOMPLETE), cwd, had_response_file=True, created=created
            )
            mod.assert_no_foreign_rsp_forward(
                ghc, cwd, str(INCOMPLETE), sds, created, exec_cwd=_exec_cwd
            )
            at = [a for a in ghc if a.startswith("@")][0]
            self.assertTrue(at.startswith("@.p-det-optp-out-stable/ghc."))
            self.assertEqual(len(mod.created_rsp_paths(created)), 1)
        finally:
            os.chdir(ROOT)
            td.cleanup()


class Post104000ZBoundaryTests(unittest.TestCase):
    def test_proposal_is_diagnostic_not_semantic(self) -> None:
        text = (EV / "proposal.md").read_text(encoding="utf-8")
        self.assertIn("diagnostic only", text.lower())
        self.assertIn("no semantic", text.lower())
        self.assertIn("594d9b63", text)

    def test_comparison_documents_gate_movement(self) -> None:
        rc = (EV / "root-cause-comparison.md").read_text(encoding="utf-8")
        self.assertIn("9bf3ccec", rc)
        self.assertIn("dest_root_not_writable", rc)
        self.assertIn("shadow relative path escapes cwd", rc)
        self.assertIn("ghc.*.rsp", rc)
        self.assertIn("unknown", rc.lower())


class Post104000ZReviewMetaTests(unittest.TestCase):
    def test_review_may_diagnostic_capture_only(self) -> None:
        report = json.loads((REVIEW / "report.json").read_text(encoding="utf-8"))
        self.assertTrue(report["verdict"]["diagnostic_capture_may_proceed"])
        self.assertFalse(report["verdict"]["semantic_wire_may_proceed"])
        self.assertFalse(report["verdict"]["semantic_change_in_slice"])


if __name__ == "__main__":
    unittest.main()
