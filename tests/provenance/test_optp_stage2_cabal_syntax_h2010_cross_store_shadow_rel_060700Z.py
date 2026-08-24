#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""044400Z/060700Z H2010 cross-store rel_has_store_hash semantic tests.

FACT (044400Z): cwd under cabal-src store and dest under $out →
approved_shadow_relative_optp gate rel_has_store_hash.
"""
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
    "2026-08-24T060700Z-0020-p-det-optp-stage2-cabal-syntax-h2010-cross-store-shadow-rel"
)
BASE = EV / "base_optp_out_stable.py"
BASE_SHA = (
    "594d9b6358aeae377e7502246c4494dae8ab2bd57c61cd70dab1f93f204b070d"
)
SHADOW = ".p-det-optp-out-stable"
STORE_SRC = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-cabal-src"
STORE_OUT = "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-ghc-jvm-out"
STORE_EVIL = "cccccccccccccccccccccccccccccccc-evil"


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_xstore_" + path.stem, path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _cross_store_tree(mod):
    """cabal-src cwd + $out shadow — 044400Z class."""
    td = tempfile.TemporaryDirectory(prefix="optp-xstore-")
    root = Path(td.name)
    nix_store = root / "nix" / "store"
    src_pkg = nix_store / STORE_SRC / "Cabal-syntax"
    src_pkg.mkdir(parents=True)
    (src_pkg / "src").mkdir()
    out = nix_store / STORE_OUT
    build = (
        out
        / "stage2"
        / "build"
        / "host"
        / "aarch64-apple-darwin"
        / "Cabal-syntax-3.17.0.0"
        / "build"
    )
    build.mkdir(parents=True)
    macros = build / "autogen" / "cabal_macros.h"
    macros.parent.mkdir(parents=True)
    macros.write_text("#define X 1\n", encoding="utf-8")
    os.chmod(src_pkg, stat.S_IRUSR | stat.S_IXUSR)
    os.chmod(src_pkg.parent, stat.S_IRUSR | stat.S_IXUSR)
    return td, out, src_pkg, build, macros


class CrossStorePinTests(unittest.TestCase):
    def test_base_helper_frozen(self) -> None:
        self.assertEqual(_sha256(BASE), BASE_SHA)
        self.assertIn("approved_shadow_relative_optp", BASE.read_text(encoding="utf-8"))
        self.assertNotIn("choose_approved_shadow_rel_base", BASE.read_text(encoding="utf-8"))

    def test_live_has_cross_store_fallback(self) -> None:
        src = LIVE.read_text(encoding="utf-8")
        self.assertIn("choose_approved_shadow_rel_base", src)
        self.assertIn("ok_rel_base_shadow", src)
        self.assertIn("cross_store_exec_cwd", src)
        self.assertNotEqual(_sha256(LIVE), BASE_SHA)


class CrossStoreFailFirstTests(unittest.TestCase):
    def test_base_rejects_cross_store_with_rel_has_store_hash(self) -> None:
        base = _load(BASE)
        td, out, src_pkg, build, macros = _cross_store_tree(base)
        try:
            dest = base.materialize_one(
                str(macros),
                str(out),
                str(build),
                [str(out), str(src_pkg)],
                cwd=str(src_pkg),
            )
            gate = base.approved_shadow_relative_fail_gate(
                dest,
                os.path.realpath(str(src_pkg)),
                [str(build)],
                [str(out), str(src_pkg)],
            )
            self.assertEqual(gate, "rel_has_store_hash")
            with self.assertRaises(base.OptPOutStableError) as ctx:
                base.approved_shadow_relative_optp(
                    dest,
                    os.path.realpath(str(src_pkg)),
                    [str(build)],
                    [str(out), str(src_pkg)],
                )
            self.assertEqual(str(ctx.exception), "shadow relative path escapes cwd")
        finally:
            os.chmod(src_pkg, 0o755)
            os.chmod(src_pkg.parent, 0o755)
            td.cleanup()


class CrossStorePositiveTests(unittest.TestCase):
    def test_live_cross_store_uses_shadow_rel_base_and_exec_cwd(self) -> None:
        live = _load(LIVE)
        td, out, src_pkg, build, macros = _cross_store_tree(live)
        try:
            argv = [
                "--make",
                "-fbuilding-cabal-package",
                "-XHaskell2010",
                "-hide-all-packages",
                "-optP-include",
                "-optP" + str(macros),
                "-outputdir" + str(build),
                "-odir" + str(build),
                "-i" + str(src_pkg / "src"),
                "Distribution.Fields",
            ]
            result = live.transform(argv, str(out), str(src_pkg))
            self.assertFalse(result.passthrough)
            self.assertIsNotNone(result.exec_cwd)
            self.assertEqual(
                os.path.realpath(result.exec_cwd), os.path.realpath(str(build))
            )
            optp = None
            for i, a in enumerate(result.argv):
                if a == "-optP" and i + 1 < len(result.argv):
                    optp = result.argv[i + 1]
                    break
                if (
                    a.startswith("-optP")
                    and len(a) > len("-optP")
                    and not a.startswith("-optP-")
                ):
                    optp = a[len("-optP") :]
                    break
            self.assertIsNotNone(optp)
            assert optp is not None
            self.assertTrue(optp.startswith(SHADOW + "/"), optp)
            self.assertFalse(live.rel_has_store_hash_component(optp))
            joined = os.path.normpath(os.path.join(result.exec_cwd, optp))
            self.assertTrue(os.path.isfile(joined))
            # -i was package-relative; must be absolutized for exec_cwd switch
            i_flags = [
                a for a in result.argv if a.startswith("-i") and len(a) > 2
            ]
            self.assertTrue(any(a.startswith("-i/") for a in i_flags), i_flags)
        finally:
            os.chmod(src_pkg, 0o755)
            os.chmod(src_pkg.parent, 0o755)
            td.cleanup()

    def test_live_same_store_sibling_keeps_process_cwd(self) -> None:
        live = _load(LIVE)
        td = tempfile.TemporaryDirectory(prefix="optp-sibling-")
        try:
            root = Path(td.name)
            out = root / "out"
            pkg = out / "stage2" / "src" / "Cabal-syntax"
            build = out / "stage2" / "build" / "Cabal-syntax" / "build"
            pkg.mkdir(parents=True)
            build.mkdir(parents=True)
            macros = build / "autogen" / "cabal_macros.h"
            macros.parent.mkdir(parents=True)
            macros.write_text("#define X 1\n", encoding="utf-8")
            os.chmod(pkg, stat.S_IRUSR | stat.S_IXUSR)
            argv = [
                "--make",
                "-fbuilding-cabal-package",
                "-XHaskell2010",
                "-hide-all-packages",
                "-optP-include",
                "-optP" + str(macros),
                "-outputdir" + str(build),
                "-odir" + str(build),
                "Distribution.Fields",
            ]
            result = live.transform(argv, str(out), str(pkg))
            self.assertIsNone(result.exec_cwd)
            optp = None
            for i, a in enumerate(result.argv):
                if a == "-optP" and i + 1 < len(result.argv):
                    optp = result.argv[i + 1]
                elif a.startswith("-optP") and len(a) > len("-optP"):
                    optp = a[len("-optP") :]
            self.assertIsNotNone(optp)
            assert optp is not None
            self.assertIn("..", optp)
            self.assertFalse(live.rel_has_store_hash_component(optp))
        finally:
            os.chmod(pkg, 0o755)
            td.cleanup()


class CrossStoreBoundaryTests(unittest.TestCase):
    def test_store_hash_under_shadow_still_rejected(self) -> None:
        live = _load(LIVE)
        td = tempfile.TemporaryDirectory(prefix="optp-evil-hash-")
        try:
            cwd = Path(td.name) / "cwd"
            sd = Path(td.name) / "sd"
            cwd.mkdir()
            sd.mkdir()
            evil = sd / SHADOW / STORE_EVIL / "cabal_macros.h"
            evil.parent.mkdir(parents=True)
            evil.write_text("x", encoding="utf-8")
            gate = live.approved_shadow_relative_fail_gate(
                str(evil),
                str(cwd),
                [str(sd)],
                [str(td.name)],
            )
            self.assertEqual(gate, "rel_has_store_hash")
            # Fallback also fails: rel from sd still embeds store-hash component
            base = live.choose_approved_shadow_rel_base(
                str(evil),
                str(cwd),
                [str(sd)],
                [str(td.name)],
            )
            self.assertEqual(os.path.realpath(base), os.path.realpath(str(cwd)))
            with self.assertRaises(live.OptPOutStableError):
                live.approved_shadow_relative_optp(
                    str(evil),
                    str(cwd),
                    [str(sd)],
                    [str(td.name)],
                )
        finally:
            td.cleanup()

    def test_choose_base_prefers_cwd_when_ok(self) -> None:
        live = _load(LIVE)
        td = tempfile.TemporaryDirectory(prefix="optp-prefer-cwd-")
        try:
            cwd = Path(td.name) / "pkg"
            build = cwd / "build"
            build.mkdir(parents=True)
            dest = build / SHADOW / "h.h"
            dest.parent.mkdir(parents=True)
            dest.write_text("x", encoding="utf-8")
            base = live.choose_approved_shadow_rel_base(
                str(dest),
                str(cwd),
                [str(build)],
                [str(td.name)],
            )
            self.assertEqual(os.path.realpath(base), os.path.realpath(str(cwd)))
        finally:
            td.cleanup()


class CrossStoreEvidenceTests(unittest.TestCase):
    def test_evidence_documents_044400Z_class(self) -> None:
        text = (EV / "root-cause.md").read_text(encoding="utf-8")
        self.assertIn("rel_has_store_hash", text)
        self.assertIn("capwlpx", text)
        self.assertIn("choose_approved_shadow_rel_base", text)
        m = (EV / "measurements.json").read_text(encoding="utf-8")
        self.assertIn(BASE_SHA, m)


if __name__ == "__main__":
    unittest.main()
