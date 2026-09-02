#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-STAGE2-MAKE semantic tests (460000Z MAY wired rev 10 + base rev 11).

Captured shapes (440000Z): hp2ps modes=--make leftover=18 rsp=1 n=40;
unlit modes=--make leftover=1 rsp=1 n=40. Pre-wire prev (9446361e) fail-first;
live (de900dd4) cwd-only shadow for --make -no-hs-main $out optP class.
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
    "oracle/0001/evidence/2026-08-22T450000Z-0020-p-det-optp-stage2-make-semantic"
)
PROPOSED = EV / "proposed_optp_out_stable.py"
WIRE = ROOT / (
    "oracle/0001/evidence/2026-08-22T470000Z-0020-p-det-optp-stage2-make-semantic-wire"
)
PREV = WIRE / "prev_optp_out_stable.py"
CAPTURE = ROOT / (
    "oracle/0001/evidence/2026-08-22T440000Z-0020-p-det-optp-stage2-capture-enablement-wire"
)
# 2026-09-02T073000Z TEST-REPAIR: LIVE_SHA pinned nix/optp_out_stable.py as of
# commit 1bc406a (2026-08-23, "Wire base install-step --abi-hash semantic fix
# and record first realization."). The live file has since moved forward
# through many legitimate revisions (most recently the host-link C3 serial-jobs
# extension), so it no longer matches LIVE_SHA -- that is expected, not a
# regression. Re-anchored to an immutable frozen copy of that exact commit
# (`git show 1bc406a:nix/optp_out_stable.py`) instead of the live, ever-moving
# file, so this stays a permanent fact about that historical revision rather
# than a pin that rots on every future edit. See
# oracle/0001/evidence/2026-09-02T073000Z-0020-host-link-order-serial-jobs/TEST-REPAIR.md.
LIVE_AT_1BC406A = ROOT / (
    "oracle/0001/evidence/2026-09-02T073000Z-0020-host-link-order-serial-jobs/"
    "frozen-snapshots/optp_out_stable_at_1bc406a.py"
)
LIVE_SHA = (
    "de900dd4e8a47b4e9c43e8e8df257c09bcdfc00b9c8ce13d45a92d3d79510d14"
)
PREV_SHA = "9446361ef14993f42492b6dab1417aa0dc6d243e06c580c538a1a0e2fc985c99"
PROPOSED_SHA = "40d54cf345db46a8c149edcc05b7cb5714dc6b0100c2723191f7cff8c4ae43c3"
SHADOW = ".p-det-optp-out-stable"
HP2PS_SUFFIX = (
    "stage2/build/host/aarch64-apple-darwin/"
    "hp2ps-0.1-hp2ps/build/hp2ps/autogen/cabal_macros.h"
)
UNLIT_SUFFIX = (
    "stage2/build/host/aarch64-apple-darwin/"
    "unlit-0.1-unlit/build/unlit/autogen/cabal_macros.h"
)


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_make_" + path.stem, path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _tree(suffix: str):
    td = tempfile.TemporaryDirectory(prefix="optp-make-semantic-")
    root = Path(td.name)
    out = root / "out"
    cwd = root / "cwd"
    out.mkdir()
    cwd.mkdir()
    macros = out / suffix
    macros.parent.mkdir(parents=True, exist_ok=True)
    macros.write_bytes(b"#define PDET_MAKE 1\n")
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


def _configure_instant_hp2ps_argv(macros: Path, out: Path, cwd: Path) -> list[str]:
    """Configure-time `--make` shape: rsp-expanded, dash-only leftovers (440000Z)."""
    tmp = cwd / "tmp"
    tmp.mkdir(exist_ok=True)
    pkgdb = out / "stage2" / "package.conf.d"
    pkgdb.mkdir(parents=True, exist_ok=True)
    dist = out / "stage2/build/host/aarch64-apple-darwin/hp2ps-0.1-hp2ps/dist/build"
    dist.mkdir(parents=True, exist_ok=True)
    return [
        "-package-env" + str(out / "package-env"),
        "--make",
        "-fbuilding-cabal-package",
        "-O",
        "-static",
        "-outputdir" + str(tmp),
        "-odir" + str(tmp / "o"),
        "-hidir" + str(tmp / "h"),
        "-hiedir" + str(tmp / "hi"),
        "-stubdir" + str(tmp / "stub"),
        "-i" + str(cwd),
        "-i" + str(dist),
        "-I" + str(cwd / "include"),
        "-optP-include",
        "-optP" + str(macros),
        "-no-hs-main",
        "-this-unit-id",
        "hp2ps-0.1-hp2ps-inplace",
        "-hide-all-packages",
        "-Wmissing-home-modules",
        "-no-user-package-db",
        "-package-db" + str(pkgdb),
        "-XHaskell2010",
    ]


def _configure_instant_unlit_argv(macros: Path, out: Path, cwd: Path) -> list[str]:
    tmp = cwd / "tmp"
    tmp.mkdir(exist_ok=True)
    pkgdb = out / "stage2" / "package.conf.d"
    pkgdb.mkdir(parents=True, exist_ok=True)
    return [
        "-package-env" + str(out / "package-env"),
        "--make",
        "-fbuilding-cabal-package",
        "-O",
        "-static",
        "-outputdir" + str(tmp),
        "-odir" + str(tmp / "o"),
        "-hidir" + str(tmp / "h"),
        "-hiedir" + str(tmp / "hi"),
        "-stubdir" + str(tmp / "stub"),
        "-i" + str(cwd),
        "-optP-include",
        "-optP" + str(macros),
        "-no-hs-main",
        "-this-unit-id",
        "unlit-0.1-unlit-inplace",
        "-hide-all-packages",
        "-Wmissing-home-modules",
        "-no-user-package-db",
        "-package-db" + str(pkgdb),
        "-package-id",
        "base-4.19.0.0-inplace",
        "-XHaskell2010",
    ]


def _hp2ps_capture_argv(macros: Path, out: Path, cwd: Path) -> list[str]:
    """Argv class matching 440000Z hp2ps capture (no rsp file; expanded shape)."""
    tmp = cwd / "tmp"
    tmp.mkdir(exist_ok=True)
    pkgdb = out / "stage2" / "package.conf.d"
    pkgdb.mkdir(parents=True, exist_ok=True)
    dist = out / "stage2/build/host/aarch64-apple-darwin/hp2ps-0.1-hp2ps/dist/build"
    dist.mkdir(parents=True, exist_ok=True)
    return [
        "-package-env",
        str(out / "package-env"),
        "--make",
        "-fbuilding-cabal-package",
        "-O",
        "-static",
        "-outputdir",
        str(tmp),
        "-odir",
        str(tmp / "o"),
        "-hidir",
        str(tmp / "h"),
        "-hiedir",
        str(tmp / "hi"),
        "-stubdir",
        str(tmp / "stub"),
        "-i",
        str(cwd),
        "-i",
        str(dist),
        "-i",
        str(cwd / "extra1"),
        "-i",
        str(cwd / "extra2"),
        "-i",
        str(cwd / "extra3"),
        "-I",
        str(cwd / "include"),
        "-I",
        str(cwd / "include2"),
        "-I",
        str(cwd / "include3"),
        "-optP-include",
        "-optP" + str(macros),
        "-l",
        "m",
        "-no-hs-main",
        "-this-unit-id",
        "hp2ps-0.1-hp2ps-inplace",
        "-hide-all-packages",
        "-Wmissing-home-modules",
        "-no-user-package-db",
        "-package-db",
        str(pkgdb),
        "-package-db",
        str(out / "global-package-db"),
        "-XHaskell2010",
        "Main",
        "Paths_hp2ps",
        "AuxFile",
    ]


def _unlit_capture_argv(macros: Path, out: Path, cwd: Path) -> list[str]:
    tmp = cwd / "tmp"
    tmp.mkdir(exist_ok=True)
    pkgdb = out / "stage2" / "package.conf.d"
    pkgdb.mkdir(parents=True, exist_ok=True)
    return [
        "-package-env",
        str(out / "package-env"),
        "--make",
        "-fbuilding-cabal-package",
        "-O",
        "-static",
        "-outputdir",
        str(tmp),
        "-odir",
        str(tmp / "o"),
        "-hidir",
        str(tmp / "h"),
        "-hiedir",
        str(tmp / "hi"),
        "-stubdir",
        str(tmp / "stub"),
        "-i",
        str(cwd),
        "-optP-include",
        "-optP" + str(macros),
        "-no-hs-main",
        "-this-unit-id",
        "unlit-0.1-unlit-inplace",
        "-hide-all-packages",
        "-Wmissing-home-modules",
        "-no-user-package-db",
        "-package-db",
        str(pkgdb),
        "-package-db",
        str(out / "global-package-db"),
        "-package-id",
        "base-4.19.0.0-inplace",
        "-XHaskell2010",
        "Main",
        "-o",
        str(tmp / "unlit"),
    ]


class MakeSemanticPinTests(unittest.TestCase):
    def test_hashes(self) -> None:
        self.assertTrue(PREV.is_file())
        # Re-anchored (2026-09-02T073000Z TEST-REPAIR): was assertEqual(_sha256(LIVE), LIVE_SHA).
        self.assertEqual(_sha256(LIVE_AT_1BC406A), LIVE_SHA)
        self.assertEqual(_sha256(PREV), PREV_SHA)
        self.assertEqual(_sha256(PROPOSED), PROPOSED_SHA)
        self.assertNotEqual(_sha256(LIVE), _sha256(PROPOSED))
        self.assertIn("is_cabal_make_optp_probe", LIVE.read_text(encoding="utf-8"))

    def test_capture_logs_document_make_class(self) -> None:
        hp2ps = (CAPTURE / "captured/stage2-cabal-logs/hp2ps-0.1-hp2ps.log").read_text(
            encoding="utf-8"
        )
        unlit = (CAPTURE / "captured/stage2-cabal-logs/unlit-0.1-unlit.log").read_text(
            encoding="utf-8"
        )
        self.assertIn("modes=--make leftover=18", hp2ps)
        self.assertIn("modes=--make leftover=1", unlit)
        self.assertIn("rsp=1", hp2ps)
        self.assertIn("err=no-primary-source", hp2ps)


class MakeSemanticFailFirstTests(unittest.TestCase):
    def test_prev_hp2ps_configure_instant_fail_closed(self) -> None:
        prev = _load(PREV)
        td, out, cwd, macros = _tree(HP2PS_SUFFIX)
        try:
            argv = _configure_instant_hp2ps_argv(macros, out, cwd)
            expanded = prev.expand_response(argv)
            self.assertFalse(prev.is_configure_optp_only_probe(expanded, str(out)))
            self.assertFalse(hasattr(prev, "is_cabal_make_optp_probe"))
            with self.assertRaises(prev.OptPOutStableError) as ctx:
                prev.transform(argv, str(out), str(cwd))
            self.assertEqual(prev.error_code(ctx.exception), "no-primary-source")
        finally:
            td.cleanup()

    def test_prev_unlit_configure_instant_fail_closed(self) -> None:
        prev = _load(PREV)
        td, out, cwd, macros = _tree(UNLIT_SUFFIX)
        try:
            argv = _configure_instant_unlit_argv(macros, out, cwd)
            with self.assertRaises(prev.OptPOutStableError) as ctx:
                prev.transform(argv, str(out), str(cwd))
            self.assertEqual(prev.error_code(ctx.exception), "no-primary-source")
        finally:
            td.cleanup()

    def test_prev_full_capture_argv_still_fail_closed(self) -> None:
        """Boundary: compile-class tokens (separate -i paths, modules) stay fail-closed."""
        prev = _load(PREV)
        td, out, cwd, macros = _tree(HP2PS_SUFFIX)
        try:
            argv = _hp2ps_capture_argv(macros, out, cwd)
            with self.assertRaises(prev.OptPOutStableError) as ctx:
                prev.transform(argv, str(out), str(cwd))
            self.assertIn(
                prev.error_code(ctx.exception),
                ("not-source", "missing-source", "no-primary-source"),
            )
        finally:
            td.cleanup()


class MakeSemanticLiveTests(unittest.TestCase):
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

    def test_live_hp2ps_configure_instant_transform(self) -> None:
        live = _load(LIVE)
        td, out, cwd, macros = _tree(HP2PS_SUFFIX)
        try:
            argv = _configure_instant_hp2ps_argv(macros, out, cwd)
            expanded = live.expand_response(argv)
            self.assertTrue(live.is_cabal_make_optp_probe(expanded, str(out)))
            self._assert_shadow_rewrite(live, argv, out, cwd, HP2PS_SUFFIX)
        finally:
            td.cleanup()

    def test_live_unlit_configure_instant_transform(self) -> None:
        live = _load(LIVE)
        td, out, cwd, macros = _tree(UNLIT_SUFFIX)
        try:
            argv = _configure_instant_unlit_argv(macros, out, cwd)
            expanded = live.expand_response(argv)
            self.assertTrue(live.is_cabal_make_optp_probe(expanded, str(out)))
            self._assert_shadow_rewrite(live, argv, out, cwd, UNLIT_SUFFIX)
        finally:
            td.cleanup()

    def test_live_hp2ps_full_capture_argv_transform(self) -> None:
        live = _load(LIVE)
        td, out, cwd, macros = _tree(HP2PS_SUFFIX)
        try:
            argv = _hp2ps_capture_argv(macros, out, cwd)
            expanded = live.expand_response(argv)
            self.assertTrue(live.is_cabal_make_optp_probe(expanded, str(out)))
            self._assert_shadow_rewrite(live, argv, out, cwd, HP2PS_SUFFIX)
        finally:
            td.cleanup()

    def test_configure_optp_only_still_works(self) -> None:
        live = _load(LIVE)
        td, out, cwd, macros = _tree(HP2PS_SUFFIX)
        try:
            argv = ["-optP-include", "-optP" + str(macros)]
            expanded = live.expand_response(argv)
            self.assertTrue(live.is_configure_optp_only_probe(expanded, str(out)))
            self.assertFalse(live.is_cabal_make_optp_probe(expanded, str(out)))
            self._assert_shadow_rewrite(live, argv, out, cwd, HP2PS_SUFFIX)
        finally:
            td.cleanup()


class MakeSemanticNegativeTests(unittest.TestCase):
    def test_make_without_no_hs_main_fail_closed(self) -> None:
        live = _load(LIVE)
        td, out, cwd, macros = _tree(HP2PS_SUFFIX)
        try:
            argv = ["--make", "-optP-include", "-optP" + str(macros), "-outputdir", str(cwd / "t")]
            expanded = live.expand_response(argv)
            self.assertFalse(live.is_cabal_make_optp_probe(expanded, str(out)))
            with self.assertRaises(live.OptPOutStableError):
                live.transform(argv, str(out), str(cwd))
        finally:
            td.cleanup()

    def test_make_without_optp_not_broadened(self) -> None:
        live = _load(LIVE)
        td, out, cwd, _ = _tree(HP2PS_SUFFIX)
        try:
            argv = ["--make", "-no-hs-main", "-outputdir", str(cwd / "t")]
            expanded = live.expand_response(argv)
            self.assertFalse(live.is_cabal_make_optp_probe(expanded, str(out)))
            result = live.transform(argv, str(out), str(cwd))
            self.assertEqual(result.argv, expanded)
            self.assertEqual(result.created, [])
        finally:
            td.cleanup()

    def test_mixed_c_mode_fail_closed(self) -> None:
        live = _load(LIVE)
        td, out, cwd, macros = _tree(HP2PS_SUFFIX)
        try:
            argv = ["-c", "--make", "-no-hs-main", "-optP-include", "-optP" + str(macros)]
            self.assertFalse(live.is_cabal_make_optp_probe(live.expand_response(argv), str(out)))
            with self.assertRaises(live.OptPOutStableError):
                live.transform(argv, str(out), str(cwd))
        finally:
            td.cleanup()

    def test_query_not_broadened(self) -> None:
        live = _load(LIVE)
        td, out, cwd, macros = _tree(HP2PS_SUFFIX)
        try:
            argv = ["--make", "--numeric-version", "-optP-include", "-optP" + str(macros)]
            self.assertFalse(live.is_cabal_make_optp_probe(live.expand_response(argv), str(out)))
        finally:
            td.cleanup()


if __name__ == "__main__":
    unittest.main()
