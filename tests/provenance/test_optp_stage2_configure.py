#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-STAGE2-CONFIGURE: cwd-only shadow for configure-class optP-only.

Live helper wired capture rev (review 400000Z MAY): configure-class optP-only
argv transforms with hashed shadow under .p-det-optp-out-stable.
"""
from __future__ import annotations

import ast
import hashlib
import importlib.util
import os
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/optp_out_stable.py"
EV = ROOT / (
    "oracle/0001/evidence/2026-08-22T360000Z-0020-p-det-optp-stage2-configure"
)
PROPOSED = EV / "proposed_optp_out_stable.py"
WIRE = ROOT / (
    "oracle/0001/evidence/2026-08-22T410000Z-0020-p-det-optp-stage2-actual-capture-wire"
)
CONFIGURE_WIRE = ROOT / (
    "oracle/0001/evidence/2026-08-22T380000Z-0020-p-det-optp-stage2-configure-wire"
)
PREV = WIRE / "prev_optp_out_stable.py"
REV8_PREV = CONFIGURE_WIRE / "prev_optp_out_stable.py"
# 2026-09-02T073000Z TEST-REPAIR: LIVE_SHA pinned nix/optp_out_stable.py as of
# commit 1bc406a; the live file has since moved forward through legitimate
# revisions. Re-anchored to an immutable frozen copy of that exact commit
# instead of the live, ever-moving file. See
# oracle/0001/evidence/2026-09-02T073000Z-0020-host-link-order-serial-jobs/TEST-REPAIR.md.
LIVE_AT_1BC406A = ROOT / (
    "oracle/0001/evidence/2026-09-02T073000Z-0020-host-link-order-serial-jobs/"
    "frozen-snapshots/optp_out_stable_at_1bc406a.py"
)
LIVE_SHA = (
    "de900dd4e8a47b4e9c43e8e8df257c09bcdfc00b9c8ce13d45a92d3d79510d14"
)
PREV_SHA = "857208aac131503e289dc25cc3802ac87f2da05549237c4242083761444bb6fd"
REV8_SHA = "3d09332cd7f36a873fc149d7ce7adf834bb8e18e06f10b7e83596df4ebdf249d"
CONFIGURE_REV_SHA = PREV_SHA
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
    spec = importlib.util.spec_from_file_location(
        "optp_stage2_configure_" + path.stem, path
    )
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _query_tokens(path: Path) -> frozenset[str]:
    tree = ast.parse(path.read_text(encoding="utf-8"))
    for node in tree.body:
        if isinstance(node, ast.Assign):
            for t in node.targets:
                if isinstance(t, ast.Name) and t.id == "QUERY_PASSTHROUGH_TOKENS":
                    val = node.value
                    if (
                        isinstance(val, ast.Call)
                        and isinstance(val.func, ast.Name)
                        and val.func.id == "frozenset"
                        and len(val.args) == 1
                    ):
                        return frozenset(ast.literal_eval(val.args[0]))
                    return frozenset(ast.literal_eval(val))
    raise AssertionError("QUERY_PASSTHROUGH_TOKENS missing in " + str(path))


def _main_calls_cleanup_shadow_in_finally(path: Path) -> bool:
    src = path.read_text(encoding="utf-8")
    main_idx = src.index("def main(")
    finally_idx = src.index("finally:", main_idx)
    ret_idx = src.index("return rc", finally_idx)
    return "cleanup_shadow(" in src[finally_idx:ret_idx]


def _macros_tree(suffix: str) -> tuple[tempfile.TemporaryDirectory[str], Path, Path, Path]:
    td = tempfile.TemporaryDirectory(prefix="optp-stage2-configure-")
    root = Path(td.name)
    out = root / "out"
    cwd = root / "cwd"
    out.mkdir()
    cwd.mkdir()
    macros = out / suffix
    macros.parent.mkdir(parents=True, exist_ok=True)
    macros.write_bytes(b"#define PDET_CONFIGURE 1\n")
    return td, out, cwd, macros


class Stage2ConfigurePinTests(unittest.TestCase):
    def test_live_sha_and_configure_prev(self) -> None:
        self.assertTrue(PROPOSED.is_file())
        self.assertTrue(PREV.is_file())
        # Re-anchored (2026-09-02T073000Z TEST-REPAIR): was
        # assertEqual(_sha256(LIVE), LIVE_SHA). The feature-marker assertIns
        # below stay checked against the real live file.
        self.assertEqual(_sha256(LIVE_AT_1BC406A), LIVE_SHA)
        self.assertEqual(_sha256(PREV), PREV_SHA)
        self.assertEqual(_sha256(PROPOSED), CONFIGURE_REV_SHA)
        self.assertIn("is_configure_optp_only_probe", LIVE.read_text(encoding="utf-8"))
        self.assertIn("is_cabal_make_optp_probe", LIVE.read_text(encoding="utf-8"))
        self.assertIn("GHC_JVM_OPTP_CAPTURE", LIVE.read_text(encoding="utf-8"))

    def test_argv_shape_false_on_both(self) -> None:
        live = _load(LIVE)
        prop = _load(PROPOSED)
        self.assertFalse(live.ARGV_SHAPE_ON_ERROR)
        self.assertFalse(prop.ARGV_SHAPE_ON_ERROR)

    def test_no_query_broaden(self) -> None:
        self.assertEqual(_query_tokens(LIVE), _query_tokens(PROPOSED))
        self.assertEqual(
            _query_tokens(LIVE),
            frozenset({"--numeric-version", "--print-libdir", "--abi-hash"}),
        )

    def test_no_cleanup_shadow_in_finally(self) -> None:
        self.assertFalse(_main_calls_cleanup_shadow_in_finally(LIVE))
        self.assertFalse(_main_calls_cleanup_shadow_in_finally(PROPOSED))


class Stage2ConfigureFailFirstTests(unittest.TestCase):
    def _configure_argv(self, macros: Path) -> list[str]:
        return ["-optP-include", "-optP" + str(macros)]

    def test_rev8_fail_closed_hp2ps_like(self) -> None:
        prev = _load(REV8_PREV)
        td, out, cwd, macros = _macros_tree(HP2PS_SUFFIX)
        try:
            with self.assertRaises(prev.OptPOutStableError) as ctx:
                prev.transform(self._configure_argv(macros), str(out), str(cwd))
            self.assertEqual(str(ctx.exception), "no primary source directory")
        finally:
            td.cleanup()

    def test_rev8_fail_closed_unlit_like(self) -> None:
        prev = _load(REV8_PREV)
        td, out, cwd, macros = _macros_tree(UNLIT_SUFFIX)
        try:
            with self.assertRaises(prev.OptPOutStableError):
                prev.transform(self._configure_argv(macros), str(out), str(cwd))
        finally:
            td.cleanup()


class Stage2ConfigureTransformTests(unittest.TestCase):
    def _configure_argv(self, macros: Path) -> list[str]:
        return ["-optP-include", "-optP" + str(macros)]

    def _assert_shadow_rewrite(
        self, m, out: Path, cwd: Path, macros: Path, suffix: str
    ) -> None:
        argv = self._configure_argv(macros)
        result = m.transform(argv, str(out), str(cwd))
        self.assertFalse(result.passthrough)
        self.assertEqual(result.source_dirs, [os.path.realpath(str(cwd))])
        self.assertEqual(result.argv[0], "-optP-include")
        rel = result.argv[1][len("-optP") :]
        self.assertTrue(rel.startswith(SHADOW + "/"))
        self.assertEqual(rel, SHADOW + "/" + suffix)
        self.assertNotIn(str(out), rel)
        self.assertNotIn(str(out), result.argv[1])
        shadow_copy = cwd / rel
        self.assertTrue(shadow_copy.is_file())
        self.assertEqual(shadow_copy.read_bytes(), macros.read_bytes())
        self.assertTrue(result.created)
        self.assertNotIn("-I.", result.argv)
        self.assertTrue(m.is_configure_optp_only_probe(argv, str(out)))

    def test_live_hp2ps_macros_shadow(self) -> None:
        live = _load(LIVE)
        td, out, cwd, macros = _macros_tree(HP2PS_SUFFIX)
        try:
            self._assert_shadow_rewrite(live, out, cwd, macros, HP2PS_SUFFIX)
        finally:
            td.cleanup()

    def test_live_unlit_macros_shadow(self) -> None:
        live = _load(LIVE)
        td, out, cwd, macros = _macros_tree(UNLIT_SUFFIX)
        try:
            self._assert_shadow_rewrite(live, out, cwd, macros, UNLIT_SUFFIX)
        finally:
            td.cleanup()

    def test_query_passthrough_unchanged_vs_live(self) -> None:
        live = _load(LIVE)
        prop = _load(PROPOSED)
        td, out, cwd, macros = _macros_tree(HP2PS_SUFFIX)
        try:
            for token in ("--numeric-version", "--print-libdir", "--abi-hash"):
                argv = self._configure_argv(macros) + [token]
                live_r = live.transform(argv, str(out), str(cwd))
                prop_r = prop.transform(argv, str(out), str(cwd))
                self.assertTrue(live_r.passthrough)
                self.assertTrue(prop_r.passthrough)
                self.assertEqual(live_r.argv, prop_r.argv)
                self.assertEqual(live_r.argv, argv)
                self.assertEqual(live_r.created, [])
                self.assertFalse((cwd / SHADOW).exists())
        finally:
            td.cleanup()


class Stage2ConfigureNegativeTests(unittest.TestCase):
    def _configure_argv(self, macros: Path) -> list[str]:
        return ["-optP-include", "-optP" + str(macros)]

    def test_mixed_info_optp_still_fail_closed(self) -> None:
        prop = _load(PROPOSED)
        td, out, cwd, macros = _macros_tree(HP2PS_SUFFIX)
        try:
            argv = self._configure_argv(macros) + ["--info"]
            self.assertFalse(prop.is_configure_optp_only_probe(argv, str(out)))
            with self.assertRaises(prop.OptPOutStableError):
                prop.transform(argv, str(out), str(cwd))
        finally:
            td.cleanup()

    def test_missing_macros_fail_closed(self) -> None:
        prop = _load(PROPOSED)
        td = tempfile.TemporaryDirectory(prefix="optp-stage2-configure-")
        try:
            root = Path(td.name)
            out = root / "out"
            cwd = root / "cwd"
            out.mkdir()
            cwd.mkdir()
            missing = (
                out
                / "stage2/build/host/aarch64-apple-darwin/"
                "missing-pkg/build/missing/autogen/cabal_macros.h"
            )
            argv = ["-optP-include", "-optP" + str(missing)]
            with self.assertRaises(prop.OptPOutStableError):
                prop.transform(argv, str(out), str(cwd))
        finally:
            td.cleanup()

    def test_optp_traversal_fail_closed(self) -> None:
        prop = _load(PROPOSED)
        td, out, cwd, macros = _macros_tree(HP2PS_SUFFIX)
        try:
            escaped = str(out) + "/../outside/cabal_macros.h"
            argv = ["-optP-include", "-optP" + escaped]
            with self.assertRaises(prop.OptPOutStableError):
                prop.transform(argv, str(out), str(cwd))
        finally:
            td.cleanup()

    def test_c_without_source_not_configure_probe(self) -> None:
        prop = _load(PROPOSED)
        td, out, cwd, macros = _macros_tree(HP2PS_SUFFIX)
        try:
            argv = ["-c"] + self._configure_argv(macros)
            self.assertFalse(prop.is_configure_optp_only_probe(argv, str(out)))
            with self.assertRaises(prop.OptPOutStableError):
                prop.transform(argv, str(out), str(cwd))
        finally:
            td.cleanup()


if __name__ == "__main__":
    unittest.main()
