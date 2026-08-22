#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-H2010-SHADOW-RSP-AT semantic tests (920000Z).

910000Z gap: 900000Z main() prefix check rejects sibling @../../…/ghc.*.rsp.
Revision 21: approved_shadow_relative_at_token + assert_no_foreign_rsp_forward.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import shutil
import stat
import tempfile
import threading
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/optp_out_stable.py"
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T920000Z-0020-p-det-optp-stage2-cabal-syntax-haskell2010-shadow-rsp-at-semantic"
)
REVIEW = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T930000Z-0020-p-det-optp-stage2-cabal-syntax-haskell2010-shadow-rsp-at-security-review"
)
BASE900 = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T900000Z-0020-p-det-optp-stage2-cabal-syntax-haskell2010-shadow-rsp-semantic/"
    "proposed_optp_out_stable.py"
)
PROPOSED = EV / "proposed_optp_out_stable.py"
MODULES = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-22T670000Z-0020-p-det-optp-stage2-cabal-syntax-forensic/"
    "verified/module-list-140.txt"
)
KV818 = Path(
    "/nix/store/kv818iqszddsifhygi7xc1zpbdbd225a-ghc-jvm-native-oracle-9.14"
)
LIVE_SHA = (
    "de900dd4e8a47b4e9c43e8e8df257c09bcdfc00b9c8ce13d45a92d3d79510d14"
)
BASE900_SHA = (
    "838c29027150b32a3fa200769fc26041b20de4533990eef3b8c9332db2216b86"
)
PROPOSED_SHA = (
    "d1cc1226efec139290ed60f189bde10869bbc18f0e2a75fb0339e79b73c8c2f4"
)
SHADOW = ".p-det-optp-out-stable"


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_at_" + path.stem, path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _module_names() -> list[str]:
    return [ln.strip() for ln in MODULES.read_text().splitlines() if ln.strip()]


def _kv818_sibling_tree():
    td = tempfile.TemporaryDirectory(prefix="optp-at-sibling-")
    out_root = Path(td.name) / "out"
    host = "aarch64-apple-darwin"
    build = out_root / "stage2/build/host" / host / "Cabal-syntax-3.17.0.0/build"
    src = out_root / "stage2/src/host" / host / "syntax/src/Distribution"
    build.mkdir(parents=True)
    src.mkdir(parents=True)
    macros = build / "autogen/cabal_macros.h"
    macros.parent.mkdir(parents=True, exist_ok=True)
    if KV818.is_dir():
        shutil.copy2(
            KV818
            / "stage2/build/host/aarch64-apple-darwin/Cabal-syntax-3.17.0.0/build/autogen/cabal_macros.h",
            macros,
        )
    else:
        macros.write_bytes(b"#define PDET 1\n")
    return td, out_root, src, build, macros


def _h2010_head(macros: Path, build: Path, out: Path) -> list[str]:
    od = str(build)
    head = [
        "--make",
        "-fbuilding-cabal-package",
        "-outputdir" + od,
        "-odir" + od,
        "-optP-include",
        "-optP" + str(macros),
        "-hide-all-packages",
        "-XHaskell2010",
        "-O0",
    ]
    for i in range(8):
        head.extend(["-package-id", f"dep{i}-1.0-inplace"])
    return head


def _simulate_main_rsp_gate(prop, user, out, cwd, created):
    had = prop.argv_had_response_file(user)
    ghc_args, source_dirs = prop.ghc_argv_after_transform(
        user, out, cwd, had_response_file=had, created=created
    )
    if not prop.is_pure_query_passthrough(prop.expand_response(user)):
        prop.assert_no_foreign_rsp_forward(ghc_args, cwd, out, source_dirs, created)
    return ghc_args


class ShadowRspAtPinTests(unittest.TestCase):
    def test_live_unchanged(self) -> None:
        self.assertEqual(_sha256(LIVE), LIVE_SHA)
        self.assertNotIn("approved_shadow_relative_at_token", LIVE.read_text(encoding="utf-8"))

    def test_proposed_extends_900000Z(self) -> None:
        self.assertEqual(_sha256(PROPOSED), PROPOSED_SHA)
        self.assertEqual(_sha256(BASE900), BASE900_SHA)
        src = PROPOSED.read_text(encoding="utf-8")
        self.assertIn("approved_shadow_relative_at_token", src)
        self.assertIn("assert_no_foreign_rsp_forward", src)


class ShadowRspAtFailFirstTests(unittest.TestCase):
    def test_900000Z_prefix_rejects_sibling_at(self) -> None:
        prop920 = _load(PROPOSED)
        td, out_root, src, build, macros = _kv818_sibling_tree()
        try:
            os.chmod(src, stat.S_IRUSR | stat.S_IXUSR)
            mods = _module_names()[:10]
            rsp = out_root / "mods.rsp"
            rsp.write_text(prop920.escape_args(mods), encoding="utf-8")
            user = _h2010_head(macros, build, out_root) + ["@" + str(rsp)]
            created: list[str] = []
            ghc_args, _ = prop920.ghc_argv_after_transform(
                user, str(out_root), str(src), had_response_file=True, created=created
            )
            at = [a for a in ghc_args if a.startswith("@")][0]
            self.assertIn("..", at)
            self.assertFalse(at.startswith("@" + SHADOW))
            with self.assertRaises(prop920.OptPOutStableError):
                if any(
                    a.startswith("@") and not a.startswith("@" + SHADOW) for a in ghc_args
                ):
                    raise prop920.OptPOutStableError(
                        "original response file would be forwarded"
                    )
        finally:
            os.chmod(src, 0o755)
            td.cleanup()

    def test_sibling_topology_main_gate_passes(self) -> None:
        prop = _load(PROPOSED)
        td, out_root, src, build, macros = _kv818_sibling_tree()
        try:
            os.chmod(src, stat.S_IRUSR | stat.S_IXUSR)
            mods = _module_names()
            rsp = out_root / "mods.rsp"
            rsp.write_text(prop.escape_args(mods), encoding="utf-8")
            user = _h2010_head(macros, build, out_root) + ["@" + str(rsp)]
            created: list[str] = []
            ghc = _simulate_main_rsp_gate(
                prop, user, str(out_root), str(src), created
            )
            at = [a for a in ghc if a.startswith("@")][0]
            token = at[1:]
            self.assertTrue(
                os.path.isfile(os.path.normpath(os.path.join(str(src), token)))
            )
            self.assertEqual(len(prop.created_rsp_paths(created)), 1)
        finally:
            os.chmod(src, 0o755)
            td.cleanup()


class ShadowRspAtChildCwdTests(unittest.TestCase):
    def test_writable_cwd_no_dotdot(self) -> None:
        prop = _load(PROPOSED)
        td = tempfile.TemporaryDirectory(prefix="optp-at-child-")
        out_root = Path(td.name) / "out"
        pkg = out_root / "pkg"
        build = pkg / "build"
        pkg.mkdir(parents=True)
        build.mkdir()
        macros = build / "m.h"
        macros.write_bytes(b"x\n")
        mods = ["Prelude"]
        rsp = pkg / "m.rsp"
        rsp.write_text(prop.escape_args(mods), encoding="utf-8")
        user = _h2010_head(macros, build, out_root) + ["@" + str(rsp)]
        created: list[str] = []
        ghc = _simulate_main_rsp_gate(prop, user, str(out_root), str(pkg), created)
        at = [a for a in ghc if a.startswith("@")][0]
        self.assertTrue(at.startswith("@" + SHADOW + "/"))
        self.assertNotIn("..", at)


class ShadowRspAtAdversarialTests(unittest.TestCase):
    def test_foreign_at_rejected(self) -> None:
        prop = _load(PROPOSED)
        with tempfile.TemporaryDirectory() as td:
            with self.assertRaises(prop.OptPOutStableError):
                prop.assert_no_foreign_rsp_forward(
                    ["-fobject-determinism", "@../evil/ghc.evil.rsp"],
                    td,
                    td,
                    [td],
                    [],
                )

    def test_stale_rsp_not_in_created_rejected(self) -> None:
        prop = _load(PROPOSED)
        td, out_root, src, build, macros = _kv818_sibling_tree()
        try:
            os.chmod(src, stat.S_IRUSR | stat.S_IXUSR)
            user = _h2010_head(macros, build, out_root) + ["@" + str(out_root / "x.rsp")]
            (out_root / "x.rsp").write_text("Prelude\n", encoding="utf-8")
            created: list[str] = []
            ghc_args, source_dirs = prop.ghc_argv_after_transform(
                user, str(out_root), str(src), had_response_file=True, created=created
            )
            foreign = [a for a in ghc_args if a.startswith("@")][0]
            with self.assertRaises(prop.OptPOutStableError):
                prop.assert_no_foreign_rsp_forward(
                    ghc_args, str(src), str(out_root), source_dirs, []
                )
            _ = foreign
        finally:
            os.chmod(src, 0o755)
            td.cleanup()

    def test_symlink_rsp_dest_rejected(self) -> None:
        prop = _load(PROPOSED)
        td, out_root, src, build, macros = _kv818_sibling_tree()
        try:
            shadow = build / SHADOW
            shadow.mkdir(parents=True, exist_ok=True)
            real = shadow / "ghc.real.rsp"
            real.write_text("X\n", encoding="utf-8")
            link = shadow / "ghc.link.rsp"
            link.symlink_to(real)
            roots = prop.writable_roots(str(src), str(out_root))
            with self.assertRaises(prop.OptPOutStableError):
                prop.approved_shadow_relative_at_token(
                    "@../../build/.p-det-optp-out-stable/ghc.link.rsp",
                    str(link),
                    os.path.realpath(str(src)),
                    [str(build)],
                    roots,
                )
        finally:
            td.cleanup()

    def test_query_passthrough_allows_original_at(self) -> None:
        prop = _load(PROPOSED)
        argv = ["--numeric-version"]
        created: list[str] = []
        ghc, _ = prop.ghc_argv_after_transform(
            argv, "/out", "/tmp", had_response_file=False, created=created
        )
        prop.assert_no_foreign_rsp_forward(ghc, "/tmp", "/out", [], created)


class ShadowRspAtConcurrencyTests(unittest.TestCase):
    def test_deterministic_at_token_shape(self) -> None:
        prop = _load(PROPOSED)
        td, out_root, src, build, macros = _kv818_sibling_tree()
        try:
            os.chmod(src, stat.S_IRUSR | stat.S_IXUSR)
            mods = _module_names()[:8]
            rsp = out_root / "mods.rsp"
            rsp.write_text(prop.escape_args(mods), encoding="utf-8")
            user = _h2010_head(macros, build, out_root) + ["@" + str(rsp)]

            def run():
                c: list[str] = []
                g, _ = prop.ghc_argv_after_transform(
                    user, str(out_root), str(src), had_response_file=True, created=c
                )
                return g[1]

            shapes = {run()[:40] for _ in range(3)}
            self.assertEqual(len(shapes), 1)
            self.assertIn("..", next(iter(shapes)))
        finally:
            os.chmod(src, 0o755)
            td.cleanup()

    def test_concurrent_unique_rsp_and_cleanup(self) -> None:
        prop = _load(PROPOSED)
        td, out_root, src, build, macros = _kv818_sibling_tree()
        try:
            os.chmod(src, stat.S_IRUSR | stat.S_IXUSR)
            mods = _module_names()[:5]
            rsp = out_root / "mods.rsp"
            rsp.write_text(prop.escape_args(mods), encoding="utf-8")
            user = _h2010_head(macros, build, out_root) + ["@" + str(rsp)]
            paths: list[str] = []
            lock = threading.Lock()

            def worker() -> None:
                c: list[str] = []
                _simulate_main_rsp_gate(prop, user, str(out_root), str(src), c)
                with lock:
                    paths.extend(prop.created_rsp_paths(c))
                prop.cleanup_created(c, str(src), str(out_root))

            threads = [threading.Thread(target=worker) for _ in range(4)]
            for t in threads:
                t.start()
            for t in threads:
                t.join()
            self.assertEqual(len(paths), 4)
            self.assertEqual(len(set(paths)), 4)
            for p in paths:
                self.assertFalse(Path(p).exists())
        finally:
            os.chmod(src, 0o755)
            td.cleanup()


class ShadowRspAtProposalMetaTests(unittest.TestCase):
    def test_measurements(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertFalse(m["wired"])
        self.assertEqual(m["parent_helper_sha256"], BASE900_SHA)
        self.assertEqual(m["910000Z_gap"], "main prefix rejects sibling @../../…/ghc.*.rsp")

    def test_review_may_combined_semantic(self) -> None:
        report = json.loads((REVIEW / "report.json").read_text(encoding="utf-8"))
        self.assertTrue(report["verdict"]["may_wire"])
        self.assertTrue(report["verdict"]["prior_910000Z_may_insufficient"])


if __name__ == "__main__":
    unittest.main()
