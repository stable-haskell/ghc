#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-H2010-SHADOW-RSP semantic tests (900000Z).

890000Z FACT: shadow header under writable shadow_root; no ghc.*.rsp.
Offline repro: transform OK then unique_rsp_path(cwd) PermissionError on
read-only cwd. Proposal places rsp under writable source_dirs shadow root.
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
    "2026-08-23T900000Z-0020-p-det-optp-stage2-cabal-syntax-haskell2010-shadow-rsp-semantic"
)
REVIEW = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T910000Z-0020-p-det-optp-stage2-cabal-syntax-haskell2010-shadow-rsp-security-review"
)
BASE870 = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T870000Z-0020-p-det-optp-stage2-cabal-syntax-haskell2010-shadow-relative-semantic/"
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
BASE870_SHA = (
    "47d1474043b33617e7b4ea03dd82594799db632d7950790fcad89b7a5c2b0aa5"
)
PROPOSED_SHA = (
    "838c29027150b32a3fa200769fc26041b20de4533990eef3b8c9332db2216b86"
)
SHADOW = ".p-det-optp-out-stable"


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_srsp_" + path.stem, path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _module_names() -> list[str]:
    return [ln.strip() for ln in MODULES.read_text().splitlines() if ln.strip()]


def _kv818_sibling_tree():
    td = tempfile.TemporaryDirectory(prefix="optp-srsp-sibling-")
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


def _h2010_head(macros: Path, out: Path, build: Path) -> list[str]:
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


class ShadowRspPinTests(unittest.TestCase):
    def test_live_unchanged(self) -> None:
        self.assertEqual(_sha256(LIVE), LIVE_SHA)
        self.assertNotIn("writable_rsp_root", LIVE.read_text(encoding="utf-8"))

    def test_proposed_extends_870000Z(self) -> None:
        self.assertEqual(_sha256(PROPOSED), PROPOSED_SHA)
        self.assertEqual(_sha256(BASE870), BASE870_SHA)
        src = PROPOSED.read_text(encoding="utf-8")
        self.assertIn("writable_rsp_root", src)
        self.assertIn("atomic_write_text", src)


class ShadowRspFailFirstTests(unittest.TestCase):
    def test_base870_permission_error_on_readonly_cwd_rsp(self) -> None:
        base = _load(BASE870)
        prop = _load(PROPOSED)
        td, out_root, src, build, macros = _kv818_sibling_tree()
        try:
            os.chmod(src, stat.S_IRUSR | stat.S_IXUSR)
            mods = _module_names()[:12]
            rsp = out_root / "mods.rsp"
            rsp.write_text(base.escape_args(mods), encoding="utf-8")
            user = _h2010_head(macros, out_root, build) + ["@" + str(rsp)]
            with self.assertRaises(PermissionError):
                base.ghc_argv_after_transform(
                    user, str(out_root), str(src), had_response_file=True
                )
            created: list[str] = []
            ghc = prop.ghc_argv_after_transform(
                user, str(out_root), str(src), had_response_file=True, created=created
            )
            self.assertEqual(len(ghc), 2)
            self.assertTrue(ghc[1].startswith("@" + SHADOW + "/") or ".." in ghc[1])
            self.assertIn(SHADOW, ghc[1])
            rsp_files = [p for p in created if p.endswith(".rsp")]
            self.assertEqual(len(rsp_files), 1)
            self.assertTrue(Path(rsp_files[0]).is_file())
        finally:
            os.chmod(src, 0o755)
            td.cleanup()

    def test_exact_140_module_rsp_under_shadow_root(self) -> None:
        prop = _load(PROPOSED)
        td, out_root, src, build, macros = _kv818_sibling_tree()
        try:
            os.chmod(src, stat.S_IRUSR | stat.S_IXUSR)
            mods = _module_names()
            rsp = out_root / "mods.rsp"
            rsp.write_text(prop.escape_args(mods), encoding="utf-8")
            user = _h2010_head(macros, out_root, build) + ["@" + str(rsp)]
            created: list[str] = []
            ghc = prop.ghc_argv_after_transform(
                user, str(out_root), str(src), had_response_file=True, created=created
            )
            token = ghc[1][1:]
            self.assertTrue(os.path.isfile(os.path.normpath(os.path.join(str(src), token))))
            self.assertNotIn("/nix/store/", ghc[1])
        finally:
            os.chmod(src, 0o755)
            td.cleanup()


class ShadowRspAdversarialTests(unittest.TestCase):
    def test_traversal_rsp_root_rejected(self) -> None:
        prop = _load(PROPOSED)
        with tempfile.TemporaryDirectory() as td:
            ro = os.path.join(td, "ro")
            os.mkdir(ro)
            os.chmod(ro, stat.S_IRUSR | stat.S_IXUSR)
            with self.assertRaises(prop.OptPOutStableError) as ctx:
                prop.writable_rsp_root([ro], ro, [td])
            self.assertEqual(str(ctx.exception), "response file shadow root not writable")

    def test_symlink_rsp_input_rejected(self) -> None:
        prop = _load(PROPOSED)
        td, out_root, src, build, macros = _kv818_sibling_tree()
        try:
            link = out_root / "link.rsp"
            real = out_root / "real.rsp"
            real.write_text("X\n", encoding="utf-8")
            link.symlink_to(real)
            user = _h2010_head(macros, out_root, build) + ["@" + str(link)]
            with self.assertRaises(prop.OptPOutStableError):
                prop.expand_response(user)
        finally:
            td.cleanup()

    def test_query_passthrough_unchanged(self) -> None:
        prop = _load(PROPOSED)
        base = _load(BASE870)
        argv = ["--numeric-version"]
        self.assertEqual(
            prop.ghc_argv_after_transform(argv, "/out", "/tmp", had_response_file=False),
            base.ghc_argv_after_transform(argv, "/out", "/tmp", had_response_file=False),
        )

    def test_ordinary_rsp_without_probe_not_shadow_rsp(self) -> None:
        prop = _load(PROPOSED)
        td, out_root, pkg, build, macros = _kv818_sibling_tree()
        try:
            cwd = str(out_root / "pkg")
            Path(cwd).mkdir()
            rsp = Path(cwd) / "plain.rsp"
            rsp.write_text("Main\n", encoding="utf-8")
            argv = ["Main", "@" + str(rsp)]
            self.assertFalse(prop.is_cabal_library_make_haskell2010_optp_probe(argv, str(out_root)))
        finally:
            td.cleanup()

    def test_nip_separation(self) -> None:
        prop = _load(PROPOSED)
        td, out_root, src, build, macros = _kv818_sibling_tree()
        try:
            mods = ["Prelude"]
            rsp = out_root / "m.rsp"
            rsp.write_text(prop.escape_args(mods), encoding="utf-8")
            user = _h2010_head(macros, out_root, build) + ["-XNoImplicitPrelude", "@" + str(rsp)]
            expanded = prop.expand_response(user)
            self.assertTrue(prop.is_cabal_library_make_optp_probe(expanded, str(out_root)))
            self.assertFalse(
                prop.is_cabal_library_make_haskell2010_optp_probe(expanded, str(out_root))
            )
        finally:
            td.cleanup()


class ShadowRspConcurrencyTests(unittest.TestCase):
    def test_concurrent_rsp_paths_unique(self) -> None:
        prop = _load(PROPOSED)
        td, out_root, src, build, macros = _kv818_sibling_tree()
        try:
            os.chmod(src, stat.S_IRUSR | stat.S_IXUSR)
            mods = _module_names()[:6]
            rsp = out_root / "mods.rsp"
            rsp.write_text(prop.escape_args(mods), encoding="utf-8")
            user = _h2010_head(macros, out_root, build) + ["@" + str(rsp)]
            paths: list[str] = []
            lock = threading.Lock()

            def worker() -> None:
                created: list[str] = []
                prop.ghc_argv_after_transform(
                    user, str(out_root), str(src), had_response_file=True, created=created
                )
                rsp_paths = [p for p in created if p.endswith(".rsp")]
                with lock:
                    paths.extend(rsp_paths)

            threads = [threading.Thread(target=worker) for _ in range(4)]
            for t in threads:
                t.start()
            for t in threads:
                t.join()
            self.assertEqual(len(paths), 4)
            self.assertEqual(len(set(paths)), 4)
        finally:
            os.chmod(src, 0o755)
            td.cleanup()

    def test_cleanup_on_error_preserves_header(self) -> None:
        prop = _load(PROPOSED)
        td, out_root, src, build, macros = _kv818_sibling_tree()
        try:
            os.chmod(src, stat.S_IRUSR | stat.S_IXUSR)
            mods = ["Prelude"]
            rsp = out_root / "mods.rsp"
            rsp.write_text(prop.escape_args(mods), encoding="utf-8")
            user = _h2010_head(macros, out_root, build) + ["@" + str(rsp)]
            created: list[str] = []
            prop.ghc_argv_after_transform(
                user, str(out_root), str(src), had_response_file=True, created=created
            )
            header = [p for p in created if p.endswith("cabal_macros.h")]
            rsp_created = [p for p in created if p.endswith(".rsp")]
            prop.cleanup_created(rsp_created, str(src), str(out_root))
            self.assertTrue(Path(header[0]).is_file())
            for p in rsp_created:
                self.assertFalse(Path(p).exists())
        finally:
            os.chmod(src, 0o755)
            td.cleanup()


class ShadowRspProposalMetaTests(unittest.TestCase):
    def test_investigation_and_measurements(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertFalse(m["wired"])
        self.assertEqual(m["proposed_helper_sha256"], PROPOSED_SHA)
        self.assertEqual(m["parent_helper_sha256"], BASE870_SHA)
        self.assertEqual(m["890000Z_host_log_sha256"], "9bf3ccec8f8d8cc1590d7f4afa5c3d97778d83815297340115af4064f05e54eb")
        self.assertEqual(m["offline_next_failure"], "PermissionError on cwd/.p-det-optp-out-stable mkdir")

    def test_review_may_semantic_only(self) -> None:
        report = json.loads((REVIEW / "report.json").read_text(encoding="utf-8"))
        self.assertTrue(report["verdict"]["may_wire"])
        self.assertIn("838c2902", report["verdict"]["may_wire_scope"])


if __name__ == "__main__":
    unittest.main()
