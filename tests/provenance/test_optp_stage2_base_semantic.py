#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-STAGE2-BASE semantic tests (520000Z MAY wired rev 11).

Captured shape (500000Z): base modes=--make leftover=241 rsp=1 n=40
err=missing-source; -fbuilding-cabal-package -XNoImplicitPrelude, no -no-hs-main.
Live (de900dd4) cwd-only library --make shadow; prev (40d54cf3) fail-first.
"""
from __future__ import annotations

import hashlib
import importlib.util
import os
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/optp_out_stable.py"
EV = ROOT / (
    "oracle/0001/evidence/2026-08-22T510000Z-0020-p-det-optp-stage2-base-semantic"
)
WIRE = ROOT / (
    "oracle/0001/evidence/2026-08-22T530000Z-0020-p-det-optp-stage2-base-semantic-wire"
)
PROPOSED = EV / "proposed_optp_out_stable.py"
PREV = WIRE / "prev_optp_out_stable.py"
CAPTURE_WIRE = ROOT / (
    "oracle/0001/evidence/2026-08-22T500000Z-0020-p-det-optp-stage2-base-capture-wire"
)
MAKE_EV = ROOT / (
    "oracle/0001/evidence/2026-08-22T450000Z-0020-p-det-optp-stage2-make-semantic"
)
LIVE_SHA = (
    "de900dd4e8a47b4e9c43e8e8df257c09bcdfc00b9c8ce13d45a92d3d79510d14"
)
PREV_SHA = "40d54cf345db46a8c149edcc05b7cb5714dc6b0100c2723191f7cff8c4ae43c3"
PROPOSED_SHA = (
    "8c4fb4f12fa98b1359576fc93ad782436376ae9cf5786a1954d9753f91376f84"
)
MAKE_PROPOSED_SHA = PREV_SHA
SHADOW = ".p-det-optp-out-stable"
BASE_SUFFIX = (
    "stage2/build/host/aarch64-apple-darwin/"
    "base-4.22.0.0/build/autogen/cabal_macros.h"
)
HP2PS_SUFFIX = (
    "stage2/build/host/aarch64-apple-darwin/"
    "hp2ps-0.1-hp2ps/build/hp2ps/autogen/cabal_macros.h"
)
CAPTURE_LINE_SHA = (
    "603f926ca7f842f1b1c064f878d0a524da5fa13a2987ed39cf8edea16b2844c5"
)


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_base_" + path.stem, path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _tree(suffix: str):
    td = tempfile.TemporaryDirectory(prefix="optp-base-semantic-")
    root = Path(td.name)
    out = root / "out"
    cwd = root / "cwd"
    out.mkdir()
    cwd.mkdir()
    macros = out / suffix
    macros.parent.mkdir(parents=True, exist_ok=True)
    macros.write_bytes(b"#define PDET_BASE 1\n")
    return td, out, cwd, macros


def _optp_path_token(argv: list[str]) -> str:
    tokens = [
        a
        for a in argv
        if a.startswith("-optP") and a != "-optP-include" and len(a) > len("-optP")
    ]
    if len(tokens) != 1:
        raise AssertionError(tokens)
    return tokens[0]


def _base_capture_argv(macros: Path, out: Path, cwd: Path) -> list[str]:
    """Argv class matching 500000Z base capture (rsp-expanded glued-flag shape)."""
    tmp = cwd / "tmp"
    tmp.mkdir(exist_ok=True)
    pkgdb = out / "stage2" / "package.conf.d"
    pkgdb.mkdir(parents=True, exist_ok=True)
    dist = out / "stage2/build/host/aarch64-apple-darwin/base-4.22.0.0/dist/build"
    dist.mkdir(parents=True, exist_ok=True)
    return [
        "-package-env" + str(out / "package-env"),
        "--make",
        "-fbuilding-cabal-package",
        "-O",
        "-outputdir" + str(tmp),
        "-odir" + str(tmp / "o"),
        "-hidir" + str(tmp / "h"),
        "-hiedir" + str(tmp / "hi"),
        "-stubdir" + str(tmp / "stub"),
        "-i" + str(cwd),
        "-i" + str(dist),
        "-i" + str(cwd / "extra1"),
        "-i" + str(cwd / "extra2"),
        "-i" + str(cwd / "extra3"),
        "-I" + str(cwd / "include"),
        "-I" + str(cwd / "include2"),
        "-I" + str(cwd / "include3"),
        "-optP-include",
        "-optP" + str(macros),
        "-this-unit-id",
        "base-4.22.0.0-inplace",
        "-hide-all-packages",
        "-Wmissing-home-modules",
        "-no-user-package-db",
        "-package-db" + str(pkgdb),
        "-package-db" + str(out / "global-package-db"),
        "-package-id",
        "ghc-9.14-inplace",
        "-package-id",
        "ghc-bignum-1.0-inplace",
        "-XHaskell2010",
        "-XNoImplicitPrelude",
        "GHC.Base",
        "GHC.Num",
        "GHC.List",
        "Prelude",
    ]


def _base_capture_rsp_argv(macros: Path, out: Path, cwd: Path, m) -> list[str]:
    """Replay rsp=1: module names live in expanded tail like capture leftover=241."""
    head = [
        "-package-env",
        str(out / "package-env"),
        "--make",
        "-fbuilding-cabal-package",
        "-O",
        "-outputdir",
        str(cwd / "tmp"),
        "-odir",
        str(cwd / "tmp" / "o"),
        "-hidir",
        str(cwd / "tmp" / "h"),
        "-optP-include",
        "-optP" + str(macros),
        "-this-unit-id",
        "base-4.22.0.0-inplace",
        "-hide-all-packages",
        "-Wmissing-home-modules",
        "-no-user-package-db",
        "-package-db",
        str(out / "stage2" / "package.conf.d"),
        "-XHaskell2010",
        "-XNoImplicitPrelude",
    ]
    tail = ["GHC.Base", "GHC.Num", "GHC.List", "Prelude", "Data.Bool", "Data.Int"]
    rsp = cwd / "modules.rsp"
    rsp.write_text(m.escape_args(tail), encoding="utf-8")
    return head + ["@" + str(rsp)]


def _hp2ps_exe_argv(macros: Path, out: Path, cwd: Path) -> list[str]:
    tmp = cwd / "tmp"
    tmp.mkdir(exist_ok=True)
    pkgdb = out / "stage2" / "package.conf.d"
    pkgdb.mkdir(parents=True, exist_ok=True)
    return [
        "--make",
        "-fbuilding-cabal-package",
        "-optP-include",
        "-optP" + str(macros),
        "-no-hs-main",
        "-this-unit-id",
        "hp2ps-0.1-hp2ps-inplace",
        "-outputdir",
        str(tmp),
        "-package-db",
        str(pkgdb),
        "-XHaskell2010",
        "Main",
    ]


class BaseSemanticPinTests(unittest.TestCase):
    def test_hashes(self) -> None:
        self.assertTrue(PREV.is_file())
        self.assertEqual(_sha256(LIVE), LIVE_SHA)
        self.assertEqual(_sha256(PREV), PREV_SHA)
        self.assertEqual(_sha256(PROPOSED), PROPOSED_SHA)
        self.assertNotEqual(_sha256(LIVE), _sha256(PROPOSED))
        self.assertIn("is_cabal_make_optp_probe", LIVE.read_text(encoding="utf-8"))
        self.assertIn(
            "is_cabal_library_make_optp_probe", LIVE.read_text(encoding="utf-8")
        )

    def test_capture_evidence_pinned(self) -> None:
        cap = CAPTURE_WIRE / "captured/base-optp-argv-capture.txt"
        self.assertEqual(_sha256(cap), CAPTURE_LINE_SHA)
        text = cap.read_text(encoding="utf-8")
        self.assertIn("err=missing-source", text)
        self.assertIn("-XNoImplicitPrelude", text.replace("<mod>", ""))
        self.assertNotIn("err=no-primary-source", text)


class BaseSemanticFailFirstTests(unittest.TestCase):
    def test_prev_base_capture_argv_missing_source(self) -> None:
        prev = _load(PREV)
        td, out, cwd, macros = _tree(BASE_SUFFIX)
        try:
            argv = _base_capture_argv(macros, out, cwd)
            expanded = prev.expand_response(argv)
            self.assertFalse(prev.is_cabal_make_optp_probe(expanded, str(out)))
            self.assertFalse(hasattr(prev, "is_cabal_library_make_optp_probe"))
            with self.assertRaises(prev.OptPOutStableError) as ctx:
                prev.transform(argv, str(out), str(cwd))
            self.assertEqual(prev.error_code(ctx.exception), "missing-source")
        finally:
            td.cleanup()

    def test_prev_base_rsp_argv_missing_source(self) -> None:
        prev = _load(PREV)
        td, out, cwd, macros = _tree(BASE_SUFFIX)
        try:
            argv = _base_capture_rsp_argv(macros, out, cwd, prev)
            with self.assertRaises(prev.OptPOutStableError) as ctx:
                prev.transform(argv, str(out), str(cwd))
            self.assertEqual(prev.error_code(ctx.exception), "missing-source")
        finally:
            td.cleanup()


class BaseSemanticLiveTests(unittest.TestCase):
    def _assert_shadow_rewrite(self, m, argv: list[str], out: Path, cwd: Path, suffix: str) -> None:
        result = m.transform(argv, str(out), str(cwd))
        self.assertFalse(result.passthrough)
        self.assertEqual(result.source_dirs, [os.path.realpath(str(cwd))])
        optp = _optp_path_token(result.argv)
        rel = optp[len("-optP") :]
        self.assertTrue(rel.startswith(SHADOW + "/"))
        self.assertEqual(rel, SHADOW + "/" + suffix)
        shadow_copy = cwd / rel
        self.assertTrue(shadow_copy.is_file())
        self.assertNotIn("-I.", result.argv)

    def test_live_base_capture_transform(self) -> None:
        live = _load(LIVE)
        td, out, cwd, macros = _tree(BASE_SUFFIX)
        try:
            argv = _base_capture_argv(macros, out, cwd)
            expanded = live.expand_response(argv)
            self.assertFalse(live.is_cabal_make_optp_probe(expanded, str(out)))
            self.assertTrue(live.is_cabal_library_make_optp_probe(expanded, str(out)))
            self._assert_shadow_rewrite(live, argv, out, cwd, BASE_SUFFIX)
        finally:
            td.cleanup()

    def test_live_base_rsp_transform(self) -> None:
        live = _load(LIVE)
        td, out, cwd, macros = _tree(BASE_SUFFIX)
        try:
            argv = _base_capture_rsp_argv(macros, out, cwd, live)
            expanded = live.expand_response(argv)
            self.assertTrue(live.is_cabal_library_make_optp_probe(expanded, str(out)))
            self._assert_shadow_rewrite(live, argv, out, cwd, BASE_SUFFIX)
        finally:
            td.cleanup()

    def test_live_make_exe_probe_unchanged(self) -> None:
        live = _load(LIVE)
        td, out, cwd, macros = _tree(HP2PS_SUFFIX)
        try:
            argv = _hp2ps_exe_argv(macros, out, cwd)
            expanded = live.expand_response(argv)
            self.assertTrue(live.is_cabal_make_optp_probe(expanded, str(out)))
            self.assertFalse(live.is_cabal_library_make_optp_probe(expanded, str(out)))
            self._assert_shadow_rewrite(live, argv, out, cwd, HP2PS_SUFFIX)
        finally:
            td.cleanup()


class BaseSemanticNegativeTests(unittest.TestCase):
    def test_library_probe_false_with_no_hs_main(self) -> None:
        live = _load(LIVE)
        td, out, cwd, macros = _tree(BASE_SUFFIX)
        try:
            argv = _base_capture_argv(macros, out, cwd) + ["-no-hs-main"]
            expanded = live.expand_response(argv)
            self.assertFalse(live.is_cabal_library_make_optp_probe(expanded, str(out)))
            self.assertTrue(live.is_cabal_make_optp_probe(expanded, str(out)))
        finally:
            td.cleanup()

    def test_library_probe_false_without_x_no_implicit_prelude(self) -> None:
        live = _load(LIVE)
        td, out, cwd, macros = _tree(BASE_SUFFIX)
        try:
            argv = [a for a in _base_capture_argv(macros, out, cwd) if a != "-XNoImplicitPrelude"]
            expanded = live.expand_response(argv)
            self.assertFalse(live.is_cabal_library_make_optp_probe(expanded, str(out)))
            with self.assertRaises(live.OptPOutStableError) as ctx:
                live.transform(argv, str(out), str(cwd))
            self.assertEqual(live.error_code(ctx.exception), "missing-source")
        finally:
            td.cleanup()

    def test_library_probe_false_without_fbuilding(self) -> None:
        live = _load(LIVE)
        td, out, cwd, macros = _tree(BASE_SUFFIX)
        try:
            argv = [
                a
                for a in _base_capture_argv(macros, out, cwd)
                if a != "-fbuilding-cabal-package"
            ]
            expanded = live.expand_response(argv)
            self.assertFalse(live.is_cabal_library_make_optp_probe(expanded, str(out)))
            with self.assertRaises(live.OptPOutStableError):
                live.transform(argv, str(out), str(cwd))
        finally:
            td.cleanup()

    def test_library_probe_false_without_optp(self) -> None:
        live = _load(LIVE)
        td, out, cwd, _ = _tree(BASE_SUFFIX)
        try:
            argv = [
                "--make",
                "-fbuilding-cabal-package",
                "-XNoImplicitPrelude",
                "-outputdir",
                str(cwd / "t"),
                "Prelude",
            ]
            expanded = live.expand_response(argv)
            self.assertFalse(live.is_cabal_library_make_optp_probe(expanded, str(out)))
            result = live.transform(argv, str(out), str(cwd))
            self.assertEqual(result.argv, expanded)
            self.assertEqual(result.created, [])
        finally:
            td.cleanup()

    def test_mixed_c_mode_fail_closed(self) -> None:
        live = _load(LIVE)
        td, out, cwd, macros = _tree(BASE_SUFFIX)
        try:
            argv = [
                "-c",
                "--make",
                "-fbuilding-cabal-package",
                "-XNoImplicitPrelude",
                "-optP-include",
                "-optP" + str(macros),
                "Prelude",
            ]
            expanded = live.expand_response(argv)
            self.assertFalse(live.is_cabal_library_make_optp_probe(expanded, str(out)))
            with self.assertRaises(live.OptPOutStableError):
                live.transform(argv, str(out), str(cwd))
        finally:
            td.cleanup()

    def test_query_not_broadened(self) -> None:
        live = _load(LIVE)
        td, out, cwd, macros = _tree(BASE_SUFFIX)
        try:
            argv = [
                "--make",
                "--numeric-version",
                "-fbuilding-cabal-package",
                "-XNoImplicitPrelude",
                "-optP-include",
                "-optP" + str(macros),
            ]
            self.assertFalse(live.is_cabal_library_make_optp_probe(live.expand_response(argv), str(out)))
        finally:
            td.cleanup()


class BaseSemanticBoundaryTests(unittest.TestCase):
    def test_make_probe_body_unchanged_on_live(self) -> None:
        make_prop = MAKE_EV / "proposed_optp_out_stable.py"
        self.assertTrue(make_prop.is_file())
        self.assertNotEqual(_sha256(LIVE), _sha256(make_prop))
        self.assertEqual(_sha256(make_prop), MAKE_PROPOSED_SHA)
        live_src = LIVE.read_text(encoding="utf-8")
        make_src = make_prop.read_text(encoding="utf-8")
        self.assertIn("is_cabal_make_optp_probe", live_src)
        idx = live_src.index("def is_cabal_make_optp_probe")
        end = live_src.index("\n\n\ndef is_cabal_library_make_optp_probe", idx)
        live_fn = live_src[idx:end]
        make_idx = make_src.index("def is_cabal_make_optp_probe")
        make_end = make_src.index("\n\n\ndef is_pure_query_passthrough", make_idx)
        self.assertEqual(live_fn, make_src[make_idx:make_end])

    def test_capture_err_not_no_primary_source(self) -> None:
        cap = CAPTURE_WIRE / "captured/base-optp-argv-capture.txt"
        text = cap.read_text(encoding="utf-8")
        self.assertIn("err=missing-source", text)
        self.assertNotIn("err=no-primary-source", text)


if __name__ == "__main__":
    unittest.main()
