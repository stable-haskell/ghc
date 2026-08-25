#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wire 17 / Rev41: hsc2hs cbits Cc @rsp from read-only package cwd (175000Z).

Characterization of the post-Main OptPOutStableError seam after Revision 40
cleared GHC-82272. Revision 41: empty ``source_dirs`` + ``no_out_optp`` +
``@rsp`` + read-only package cwd must choose a writable confined ``-odir`` /
``-outputdir`` rsp root and emit a confined absolute ``@`` token (keep package
cwd so relative ``.c`` honors ``-odir``). Writable cwd still wins (libffi).

See
``oracle/0001/evidence/2026-08-25T174600Z-0020-p-det-optp-stage2-hsc2hs-bare-i-reset-standing-auth-wire-17/OPTPOUT-ANALYSIS.md``.
"""
from __future__ import annotations

import hashlib
import importlib.util
import os
import stat
import tempfile
import threading
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/optp_out_stable.py"
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-25T174600Z-0020-p-det-optp-stage2-hsc2hs-bare-i-reset-standing-auth-wire-17"
)
PKG_SOURCE = Path("/nix/store/6qyyjmklz3yi5d4yga0p4a07mp2870i1-source")
LIVE_SHA = (
    "84af39af0657d51e4e7986b744e811a91ccda0c1f18e8c97ba30ec276bd05b4c"
)
MSG = "response file shadow root not writable"
SHADOW = ".p-det-optp-out-stable"


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_w17_" + path.stem, path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _cc_argv(odir: str, autogen: str) -> list[str]:
    return [
        "-c",
        "cbits/utils.c",
        "-odir",
        odir,
        "-I" + autogen,
        "-hide-all-packages",
        "-Wall",
    ]


def _stage_tree(td: Path) -> tuple[Path, Path, Path]:
    out = td / "out"
    base = (
        out
        / "stage2/build/host/aarch64-apple-darwin/hsc2hs-0.68.10-hsc2hs/build/hsc2hs"
    )
    tmp = base / "hsc2hs-tmp"
    autogen = base / "autogen"
    tmp.mkdir(parents=True)
    autogen.mkdir(parents=True)
    (autogen / "cabal_macros.h").write_text("/* macros */\n", encoding="utf-8")
    return out, tmp, autogen


class Wire17Hsc2hsCbitsRspReadonlyCwd(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        assert EV.is_dir()
        assert _sha256(LIVE) == LIVE_SHA
        assert PKG_SOURCE.is_dir()
        assert (PKG_SOURCE / "cbits" / "utils.c").is_file()
        assert not os.access(PKG_SOURCE, os.W_OK)
        cls.live = _load(LIVE)

    def test_analysis_and_excerpt_committed(self) -> None:
        self.assertTrue((EV / "OPTPOUT-ANALYSIS.md").is_file())
        excerpt = (EV / "hsc2hs-package.log.excerpt.txt").read_text(encoding="utf-8")
        self.assertIn("[12 of 12] Compiling Main", excerpt)
        self.assertIn("OptPOutStableError", excerpt)
        pkg = (EV / "hsc2hs-package.log").read_text(encoding="utf-8")
        self.assertEqual(pkg, excerpt)

    def test_cc_rsp_readonly_cwd_uses_odir_absolute_at(self) -> None:
        """Positive (was red): RO cwd + -odir → confined absolute @ under odir."""
        mod = self.live
        td = tempfile.TemporaryDirectory(prefix="w17-cc-rsp-")
        self.addCleanup(td.cleanup)
        out, tmp, autogen = _stage_tree(Path(td.name))
        argv = _cc_argv(str(tmp), str(autogen))
        rsp = Path(td.name) / "cc.rsp"
        rsp.write_text(mod.escape_args(argv), encoding="utf-8")
        user = ["@" + str(rsp)]
        self.assertEqual(mod.resolve_transform_branch(argv, str(out)), ("no_out_optp", 0))
        created: list[str] = []
        args, sdirs, ecwd = mod.ghc_argv_after_transform(
            user,
            str(out),
            str(PKG_SOURCE),
            had_response_file=True,
            created=created,
        )
        self.assertEqual(sdirs, [])
        self.assertIsNone(ecwd)
        self.assertEqual(args[0], mod.OBJDET)
        self.assertTrue(args[1].startswith("@/"))
        at_body = args[1][1:]
        self.assertTrue(os.path.isabs(at_body))
        self.assertTrue(at_body.startswith(str(tmp.resolve())))
        self.assertIn(SHADOW, at_body)
        self.assertTrue(Path(at_body).is_file())
        self.assertEqual(len(mod.created_rsp_paths(created)), 1)
        self.assertEqual(os.path.realpath(created[0]), os.path.realpath(at_body))
        body = Path(created[0]).read_text(encoding="utf-8")
        self.assertIn("cbits/utils.c", body)
        self.assertNotIn(str(PKG_SOURCE / "cbits" / "utils.c"), body)
        mod.assert_no_foreign_rsp_forward(
            args, str(PKG_SOURCE), str(out), sdirs, created
        )

    def test_cc_rsp_writable_cwd_keeps_relative_at(self) -> None:
        """Positive: writable cwd still wins (libffi no_out_optp class)."""
        mod = self.live
        td = tempfile.TemporaryDirectory(prefix="w17-cc-writable-")
        self.addCleanup(td.cleanup)
        root = Path(td.name)
        out = root / "out"
        pkg = root / "pkg"
        build = root / "build"
        out.mkdir()
        pkg.mkdir()
        build.mkdir()
        (pkg / "cbits").mkdir()
        (pkg / "cbits" / "utils.c").write_text("int y;\n", encoding="utf-8")
        os.chmod(pkg, stat.S_IRWXU)
        argv = _cc_argv(str(build), str(build))
        rsp = pkg / "cc.rsp"
        rsp.write_text(mod.escape_args(argv), encoding="utf-8")
        user = ["@" + str(rsp)]
        created: list[str] = []
        args, sdirs, ecwd = mod.ghc_argv_after_transform(
            user,
            str(out),
            str(pkg),
            had_response_file=True,
            created=created,
        )
        self.assertEqual(sdirs, [])
        self.assertIsNone(ecwd)
        self.assertTrue(args[1].startswith("@"))
        self.assertFalse(args[1].startswith("@/"))
        self.assertIn(SHADOW, args[1])
        self.assertTrue(
            (pkg / SHADOW).is_dir(),
            msg="rsp shadow must materialize under writable cwd",
        )
        self.assertFalse(
            any(SHADOW in p and str(build) in p for p in created),
            msg="must not fall back to -odir when cwd is writable",
        )
        mod.assert_no_foreign_rsp_forward(args, str(pkg), str(out), sdirs, created)

    def test_cc_rsp_readonly_cwd_absent_odir_raises(self) -> None:
        """Negative: RO cwd without safe -odir/-outputdir still fail-closed."""
        mod = self.live
        td = tempfile.TemporaryDirectory(prefix="w17-cc-no-odir-")
        self.addCleanup(td.cleanup)
        out = Path(td.name) / "out"
        out.mkdir()
        argv = [
            "-c",
            "cbits/utils.c",
            "-hide-all-packages",
            "-Wall",
        ]
        rsp = Path(td.name) / "cc.rsp"
        rsp.write_text(mod.escape_args(argv), encoding="utf-8")
        user = ["@" + str(rsp)]
        created: list[str] = []
        with self.assertRaises(mod.OptPOutStableError) as ctx:
            mod.ghc_argv_after_transform(
                user,
                str(out),
                str(PKG_SOURCE),
                had_response_file=True,
                created=created,
            )
        self.assertEqual(str(ctx.exception), MSG)
        self.assertEqual(created, [])

    def test_cc_rsp_readonly_cwd_odir_outside_roots_raises(self) -> None:
        """Negative/boundary: -odir outside writable_roots is not a fallback."""
        mod = self.live
        td = tempfile.TemporaryDirectory(prefix="w17-cc-odir-out-")
        self.addCleanup(td.cleanup)
        out = Path(td.name) / "out"
        foreign = Path(td.name) / "foreign-odir"
        out.mkdir()
        foreign.mkdir()
        argv = _cc_argv(str(foreign), str(foreign))
        rsp = Path(td.name) / "cc.rsp"
        rsp.write_text(mod.escape_args(argv), encoding="utf-8")
        user = ["@" + str(rsp)]
        created: list[str] = []
        with self.assertRaises(mod.OptPOutStableError) as ctx:
            mod.ghc_argv_after_transform(
                user,
                str(out),
                str(PKG_SOURCE),
                had_response_file=True,
                created=created,
            )
        self.assertEqual(str(ctx.exception), MSG)

    def test_cc_rsp_concurrent_unique_under_odir(self) -> None:
        """Boundary: concurrent unique_rsp_path under shared -odir shadow."""
        mod = self.live
        td = tempfile.TemporaryDirectory(prefix="w17-cc-race-")
        self.addCleanup(td.cleanup)
        out, tmp, autogen = _stage_tree(Path(td.name))
        argv = _cc_argv(str(tmp), str(autogen))
        results: list[str] = []
        errors: list[BaseException] = []

        def once() -> None:
            try:
                rsp = Path(td.name) / f"cc-{threading.get_ident()}.rsp"
                rsp.write_text(mod.escape_args(argv), encoding="utf-8")
                created: list[str] = []
                args, _, _ = mod.ghc_argv_after_transform(
                    ["@" + str(rsp)],
                    str(out),
                    str(PKG_SOURCE),
                    had_response_file=True,
                    created=created,
                )
                results.append(args[1])
            except BaseException as exc:  # noqa: BLE001 — collect for assert
                errors.append(exc)

        threads = [threading.Thread(target=once) for _ in range(8)]
        for t in threads:
            t.start()
        for t in threads:
            t.join()
        self.assertEqual(errors, [])
        self.assertEqual(len(results), 8)
        self.assertEqual(len(set(results)), 8)

    def test_cc_rsp_cleanup_unlinks_unique_preserves_non_rsp(self) -> None:
        """Boundary: cleanup_created unlinks unique rsp; leaves other created."""
        mod = self.live
        td = tempfile.TemporaryDirectory(prefix="w17-cc-clean-")
        self.addCleanup(td.cleanup)
        out, tmp, autogen = _stage_tree(Path(td.name))
        argv = _cc_argv(str(tmp), str(autogen))
        rsp = Path(td.name) / "cc.rsp"
        rsp.write_text(mod.escape_args(argv), encoding="utf-8")
        created: list[str] = []
        args, sdirs, _ = mod.ghc_argv_after_transform(
            ["@" + str(rsp)],
            str(out),
            str(PKG_SOURCE),
            had_response_file=True,
            created=created,
        )
        rsp_path = Path(created[0])
        self.assertTrue(rsp_path.is_file())
        marker = tmp / "keep-me.txt"
        marker.write_text("keep\n", encoding="utf-8")
        created.append(str(marker))
        mod.cleanup_created(created, str(PKG_SOURCE), str(out))
        self.assertFalse(rsp_path.exists())
        self.assertTrue(marker.is_file())
        self.assertTrue((tmp / SHADOW).is_dir())
        # Forward gate still rejects after unlink of the rewritten token.
        with self.assertRaises(mod.OptPOutStableError):
            mod.assert_no_foreign_rsp_forward(
                args, str(PKG_SOURCE), str(out), sdirs, created
            )

    def test_cc_direct_no_rsp_ok_keeps_relative_c(self) -> None:
        """Boundary: without @rsp the no_out_optp path must not fail-closed."""
        mod = self.live
        td = tempfile.TemporaryDirectory(prefix="w17-cc-direct-")
        self.addCleanup(td.cleanup)
        out, tmp, autogen = _stage_tree(Path(td.name))
        argv = _cc_argv(str(tmp), str(autogen))
        created: list[str] = []
        args, sdirs, ecwd = mod.ghc_argv_after_transform(
            argv,
            str(out),
            str(PKG_SOURCE),
            had_response_file=False,
            created=created,
        )
        self.assertEqual(sdirs, [])
        self.assertIsNone(ecwd)
        self.assertIn("cbits/utils.c", args)

    def test_cc_optp_identify_source_dirs_boundary(self) -> None:
        """Boundary: -c + $out -optP is not the production Cc class."""
        mod = self.live
        td = tempfile.TemporaryDirectory(prefix="w17-cc-optp-")
        self.addCleanup(td.cleanup)
        out, tmp, autogen = _stage_tree(Path(td.name))
        macros = autogen / "cabal_macros.h"
        argv = _cc_argv(str(tmp), str(autogen)) + [
            "-optP-include",
            "-optP" + str(macros),
        ]
        self.assertEqual(
            mod.resolve_transform_branch(argv, str(out)),
            ("identify_source_dirs", 7),
        )
        created: list[str] = []
        with self.assertRaises(mod.OptPOutStableError) as ctx:
            mod.ghc_argv_after_transform(
                argv,
                str(out),
                str(PKG_SOURCE),
                had_response_file=False,
                created=created,
            )
        self.assertEqual(str(ctx.exception), "source dir is not writable")


if __name__ == "__main__":
    unittest.main()
