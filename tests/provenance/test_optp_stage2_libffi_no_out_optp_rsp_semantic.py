#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP libffi no_out_optp rsp semantic proposal (101000Z; fail-first)."""
from __future__ import annotations

import hashlib
import importlib.util
import os
import stat
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/optp_out_stable.py"
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T101000Z-0020-p-det-optp-stage2-libffi-no-out-optp-rsp-semantic"
)
BASE = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T980000Z-0020-p-det-optp-stage2-cabal-syntax-libffi-no-out-optp-shadow-rel-trace-proposal"
)
CAPTURE100 = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T100000Z-0020-p-det-optp-stage2-cabal-syntax-libffi-shadow-rel-trace-capture-wire/"
    "captured/libffi-clib-stage2-host-optp-capture.txt"
)
PROPOSED = EV / "proposed_optp_out_stable.py"
BASE_BROKEN = BASE / "proposed_optp_out_stable.py"
LIVE_SHA = (
    "de900dd4e8a47b4e9c43e8e8df257c09bcdfc00b9c8ce13d45a92d3d79510d14"
)
BASE_BROKEN_SHA = (
    "ef999da9f0f43357a543c422ebb0ccb8416e6556a6bd31931e59295ccaa40d8c"
)
PROPOSED_SHA = (
    "594d9b6358aeae377e7502246c4494dae8ab2bd57c61cd70dab1f93f204b070d"
)
SHADOW = ".p-det-optp-out-stable"


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_rsp_" + path.stem, path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _libffi_c_argv(mod, pkg: Path, out: Path, build: Path) -> list[str]:
    rsp = pkg / "compile.rsp"
    rsp.write_text(
        mod.escape_args(
            [
                "-c",
                "-fPIC",
                "-odir" + str(build),
                "-hide-all-packages",
                "-no-user-package-db",
                "-package-db",
                str(out / "pkgdb"),
                str(pkg / "src" / "java_raw_api.c"),
                "-no-rts",
            ]
        ),
        encoding="utf-8",
    )
    return ["-package-env" + str(out / "env"), "@" + str(rsp)]


def _libffi_tree(mod):
    td = tempfile.TemporaryDirectory(prefix="optp-rsp-sem-")
    root = Path(td.name)
    out = root / "out"
    pkg = root / "stage2" / "src" / "libffi-clib-3.5.2"
    build = root / "stage2" / "build" / "host" / "libffi"
    out.mkdir()
    (out / "pkgdb").mkdir()
    (out / "env").write_text("", encoding="utf-8")
    pkg.mkdir(parents=True)
    build.mkdir(parents=True)
    (pkg / "src").mkdir()
    (pkg / "src" / "java_raw_api.c").write_text("int x;\n", encoding="utf-8")
    os.chmod(pkg, stat.S_IRWXU)
    argv = _libffi_c_argv(mod, pkg, out, build)
    return td, root, out, pkg, build, argv


class LibffiNoOutOptpRspFailFirstTests(unittest.TestCase):
    def test_live_unchanged(self) -> None:
        self.assertEqual(_sha256(LIVE), LIVE_SHA)
        src = LIVE.read_text(encoding="utf-8")
        self.assertNotIn("cwd_local_rsp_relative_optp", src)
        self.assertNotIn("rsp_relative_optp", src)

    def test_base_ef999da9_pinned(self) -> None:
        self.assertEqual(_sha256(BASE_BROKEN), BASE_BROKEN_SHA)

    def test_proposed_revision_24_pinned(self) -> None:
        self.assertEqual(_sha256(PROPOSED), PROPOSED_SHA)
        src = PROPOSED.read_text(encoding="utf-8")
        self.assertIn("cwd_local_rsp_relative_optp", src)
        self.assertIn("rsp_relative_optp", src)

    def test_100000Z_capture_class_pinned(self) -> None:
        text = CAPTURE100.read_text(encoding="utf-8")
        self.assertIn("source_dirs_n=0 branch=no_out_optp", text)
        self.assertIn("dest_not_under_approved_shadow", text)


class LibffiNoOutOptpRspCapturedClassTests(unittest.TestCase):
    def test_base_raises_on_captured_class(self) -> None:
        mod = _load(BASE_BROKEN)
        td, _root, out, pkg, _build, argv = _libffi_tree(mod)
        try:
            os.chdir(pkg)
            with self.assertRaises(mod.OptPOutStableError) as ctx:
                mod.ghc_argv_after_transform(
                    argv, str(out), str(pkg), had_response_file=True, created=[]
                )
            self.assertEqual(str(ctx.exception), "shadow relative path escapes cwd")
        finally:
            os.chdir(ROOT)
            td.cleanup()

    def test_proposed_succeeds_on_captured_class(self) -> None:
        mod = _load(PROPOSED)
        td, _root, out, pkg, _build, argv = _libffi_tree(mod)
        try:
            os.chdir(pkg)
            created: list[str] = []
            ghc_args, source_dirs = mod.ghc_argv_after_transform(
                argv, str(out), str(pkg), had_response_file=True, created=created
            )
            self.assertEqual(len(source_dirs), 0)
            self.assertEqual(ghc_args[0], mod.OBJDET)
            self.assertTrue(ghc_args[1].startswith("@"))
            self.assertIn(SHADOW, ghc_args[1])
            self.assertIn("ghc.", ghc_args[1])
            mod.assert_no_foreign_rsp_forward(
                ghc_args, str(pkg), str(out), source_dirs, created
            )
        finally:
            os.chdir(ROOT)
            td.cleanup()

    def test_cwd_local_gate_ok_for_unique_rsp(self) -> None:
        mod = _load(PROPOSED)
        td = tempfile.TemporaryDirectory(prefix="optp-gate-")
        try:
            cwd = Path(td.name) / "pkg"
            cwd.mkdir()
            os.chmod(cwd, stat.S_IRWXU)
            rsp = mod.unique_rsp_path(str(cwd))
            rsp.write_text("x", encoding="utf-8")
            gate = mod.cwd_local_rsp_relative_fail_gate(
                str(rsp), str(cwd), [str(cwd)]
            )
            self.assertEqual(gate, "ok")
        finally:
            td.cleanup()


class LibffiNoOutOptpRspBoundaryTests(unittest.TestCase):
    def test_query_passthrough_unchanged(self) -> None:
        live = _load(LIVE)
        prop = _load(PROPOSED)
        argv = ["--numeric-version"]
        rl = live.transform(argv, "/out", "/cwd")
        rp = prop.transform(argv, "/out", "/cwd")
        self.assertTrue(rl.passthrough)
        self.assertTrue(rp.passthrough)
        self.assertEqual(rl.argv, rp.argv)

    def test_non_empty_source_dirs_still_requires_approved_shadow(self) -> None:
        mod = _load(PROPOSED)
        td = tempfile.TemporaryDirectory(prefix="optp-h2010-guard-")
        try:
            cwd = Path(td.name) / "src"
            sd = Path(td.name) / "build"
            cwd.mkdir()
            sd.mkdir()
            os.chmod(sd, stat.S_IRWXU)
            evil = sd / SHADOW / "ghc.evil.rsp"
            evil.parent.mkdir(parents=True)
            evil.write_text("x", encoding="utf-8")
            with self.assertRaises(mod.OptPOutStableError):
                mod.rsp_relative_optp(
                    str(evil), str(cwd), [str(cwd)], [str(cwd), str(sd)]
                )
        finally:
            td.cleanup()

    def test_dest_outside_roots_rejected(self) -> None:
        mod = _load(PROPOSED)
        td = tempfile.TemporaryDirectory(prefix="optp-roots-")
        try:
            cwd = Path(td.name) / "pkg"
            other = Path(td.name) / "other"
            cwd.mkdir()
            other.mkdir()
            os.chmod(cwd, stat.S_IRWXU)
            rsp = mod.unique_rsp_path(str(cwd))
            rsp.write_text("x", encoding="utf-8")
            gate = mod.cwd_local_rsp_relative_fail_gate(
                str(rsp), str(cwd), [str(other)]
            )
            self.assertEqual(gate, "dest_not_under_roots")
        finally:
            td.cleanup()

    def test_symlink_rsp_rejected_at_token(self) -> None:
        mod = _load(PROPOSED)
        td = tempfile.TemporaryDirectory(prefix="optp-symlink-")
        try:
            cwd = Path(td.name) / "pkg"
            cwd.mkdir()
            os.chmod(cwd, stat.S_IRWXU)
            real = mod.unique_rsp_path(str(cwd))
            real.write_text("x", encoding="utf-8")
            link = real.parent / "link.rsp"
            os.symlink(real, link)
            rel = mod.cwd_local_rsp_relative_optp(
                str(real), str(cwd), [str(cwd)]
            )
            with self.assertRaises(mod.OptPOutStableError):
                mod.approved_shadow_relative_at_token(
                    "@" + rel,
                    str(link),
                    str(cwd),
                    [],
                    [str(cwd)],
                )
        finally:
            td.cleanup()


class LibffiNoOutOptpRspProposalMetaTests(unittest.TestCase):
    def test_root_cause_documents_dispatch(self) -> None:
        rc = (EV / "root-cause.md").read_text(encoding="utf-8")
        self.assertIn("dest_not_under_approved_shadow", rc)
        self.assertIn("cwd_local_rsp_relative_optp", rc)


if __name__ == "__main__":
    unittest.main()
