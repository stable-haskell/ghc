#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP libffi no_out_optp rsp semantic proposal (101000Z; fail-first)."""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import shutil
import stat
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/optp_out_stable.py"
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T101000Z-0020-p-det-optp-stage2-libffi-no-out-optp-rsp-semantic"
)
REVIEW = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T102000Z-0020-p-det-optp-stage2-libffi-no-out-optp-rsp-semantic-review"
)
ADDENDUM = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T103000Z-0020-p-det-optp-stage2-libffi-no-out-optp-rsp-semantic-review-addendum"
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
    "2c780da1d0384297513a1b24cd1c92f260f3b106584e3855aa0e8876f493ebf3"
)
BASE_BROKEN_SHA = (
    "ef999da9f0f43357a543c422ebb0ccb8416e6556a6bd31931e59295ccaa40d8c"
)
PROPOSED_SHA = (
    "594d9b6358aeae377e7502246c4494dae8ab2bd57c61cd70dab1f93f204b070d"
)
SHADOW = ".p-det-optp-out-stable"
KV818 = Path(
    "/nix/store/kv818iqszddsifhygi7xc1zpbdbd225a-ghc-jvm-native-oracle-9.14"
)
MODULES = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-22T670000Z-0020-p-det-optp-stage2-cabal-syntax-forensic/"
    "verified/module-list-140.txt"
)
STORE_HASH_DIR = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-evil"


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


def _module_names() -> list[str]:
    return [ln.strip() for ln in MODULES.read_text().splitlines() if ln.strip()]


def _kv818_sibling_tree():
    td = tempfile.TemporaryDirectory(prefix="optp-rsp-kv818-")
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


def _h2010_head(macros: Path, build: Path) -> list[str]:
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


def _simulate_main_rsp_gate(mod, user, out, cwd, created):
    had = mod.argv_had_response_file(user)
    ghc_args, source_dirs = mod.ghc_argv_after_transform(
        user, out, cwd, had_response_file=had, created=created
    )
    if not mod.is_pure_query_passthrough(mod.expand_response(user)):
        mod.assert_no_foreign_rsp_forward(ghc_args, cwd, out, source_dirs, created)
    return ghc_args, source_dirs


class LibffiNoOutOptpRspFailFirstTests(unittest.TestCase):
    def test_live_wired_semantic(self) -> None:
        self.assertEqual(_sha256(LIVE), LIVE_SHA)
        self.assertNotEqual(LIVE_SHA, PROPOSED_SHA)
        src = LIVE.read_text(encoding="utf-8")
        self.assertIn("cwd_local_rsp_relative_optp", src)
        self.assertIn("rsp_relative_optp", src)
        self.assertIn("choose_approved_shadow_rel_base", src)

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


class LibffiNoOutOptpRspGateBranchTests(unittest.TestCase):
    def test_gate_dest_not_unique_rsp(self) -> None:
        mod = _load(PROPOSED)
        td = tempfile.TemporaryDirectory(prefix="optp-gate-uniq-")
        try:
            cwd = Path(td.name) / "pkg"
            cwd.mkdir()
            bad = cwd / SHADOW / "evil.rsp"
            bad.parent.mkdir(parents=True)
            bad.write_text("x", encoding="utf-8")
            gate = mod.cwd_local_rsp_relative_fail_gate(
                str(bad), str(cwd), [str(cwd)]
            )
            self.assertEqual(gate, "dest_not_unique_rsp")
        finally:
            td.cleanup()

    def test_gate_dest_not_under_cwd_local_shadow(self) -> None:
        mod = _load(PROPOSED)
        td = tempfile.TemporaryDirectory(prefix="optp-gate-shadow-")
        try:
            cwd = Path(td.name) / "pkg"
            other = Path(td.name) / "other"
            cwd.mkdir()
            other.mkdir()
            rsp = other / SHADOW / "ghc.test.rsp"
            rsp.parent.mkdir(parents=True)
            rsp.write_text("x", encoding="utf-8")
            gate = mod.cwd_local_rsp_relative_fail_gate(
                str(rsp), str(cwd), [str(cwd), str(other)]
            )
            self.assertEqual(gate, "dest_not_under_cwd_local_shadow")
        finally:
            td.cleanup()

    def test_gate_rel_has_store_hash(self) -> None:
        mod = _load(PROPOSED)
        td = tempfile.TemporaryDirectory(prefix="optp-gate-store-")
        try:
            cwd = Path(td.name) / "pkg"
            cwd.mkdir()
            os.chmod(cwd, stat.S_IRWXU)
            rsp = cwd / SHADOW / STORE_HASH_DIR / "ghc.test.rsp"
            rsp.parent.mkdir(parents=True)
            rsp.write_text("x", encoding="utf-8")
            gate = mod.cwd_local_rsp_relative_fail_gate(
                str(rsp), str(cwd), [str(cwd)]
            )
            self.assertEqual(gate, "rel_has_store_hash")
        finally:
            td.cleanup()

    def test_gate_rel_invalid(self) -> None:
        mod = _load(PROPOSED)
        dest = "/tmp/pkg/.p-det-optp-out-stable/ghc.test.rsp"
        cwd = "/tmp/pkg"
        with (
            mock.patch.object(mod, "is_unique_rsp_path", return_value=True),
            mock.patch.object(mod, "dest_under_cwd_local_shadow", return_value=True),
            mock.patch.object(mod, "is_under_any", return_value=True),
            mock.patch("os.path.relpath", return_value=""),
        ):
            gate = mod.cwd_local_rsp_relative_fail_gate(dest, cwd, [cwd])
        self.assertEqual(gate, "rel_invalid")

    def test_gate_relpath_bind_mismatch(self) -> None:
        mod = _load(PROPOSED)
        dest = "/tmp/pkg/.p-det-optp-out-stable/ghc.bind.rsp"
        cwd = "/tmp/pkg"
        rel = ".p-det-optp-out-stable/ghc.other.rsp"
        joined = os.path.normpath(os.path.join(cwd, rel))
        dest_norm_val = "/tmp/pkg/.p-det-optp-out-stable/ghc.bind.rsp"

        def fake_realpath(path: str) -> str:
            if path == dest:
                return dest_norm_val
            if path == joined:
                return dest_norm_val + "-mismatch"
            return os.path.realpath(path)

        with (
            mock.patch.object(mod, "is_unique_rsp_path", return_value=True),
            mock.patch.object(mod, "dest_under_cwd_local_shadow", return_value=True),
            mock.patch.object(mod, "is_under_any", return_value=True),
            mock.patch("os.path.relpath", return_value=rel),
            mock.patch("os.path.realpath", side_effect=fake_realpath),
        ):
            gate = mod.cwd_local_rsp_relative_fail_gate(dest, cwd, [cwd])
        self.assertEqual(gate, "relpath_bind_mismatch")

    def test_store_hash_rel_raises_from_optp(self) -> None:
        mod = _load(PROPOSED)
        td = tempfile.TemporaryDirectory(prefix="optp-store-optp-")
        try:
            cwd = Path(td.name) / "pkg"
            cwd.mkdir()
            os.chmod(cwd, stat.S_IRWXU)
            rsp = cwd / SHADOW / STORE_HASH_DIR / "ghc.test.rsp"
            rsp.parent.mkdir(parents=True)
            rsp.write_text("x", encoding="utf-8")
            with self.assertRaises(mod.OptPOutStableError):
                mod.cwd_local_rsp_relative_optp(str(rsp), str(cwd), [str(cwd)])
        finally:
            td.cleanup()


class LibffiNoOutOptpRspForeignAtTests(unittest.TestCase):
    def test_foreign_at_token_rejected(self) -> None:
        mod = _load(PROPOSED)
        with tempfile.TemporaryDirectory() as td:
            with self.assertRaises(mod.OptPOutStableError):
                mod.assert_no_foreign_rsp_forward(
                    [mod.OBJDET, "@../evil/ghc.evil.rsp"],
                    td,
                    td,
                    [],
                    [],
                )

    def test_stale_rsp_not_in_created_rejected_libffi_class(self) -> None:
        mod = _load(PROPOSED)
        td, _root, out, pkg, _build, argv = _libffi_tree(mod)
        try:
            os.chdir(pkg)
            created: list[str] = []
            ghc_args, source_dirs = mod.ghc_argv_after_transform(
                argv, str(out), str(pkg), had_response_file=True, created=created
            )
            with self.assertRaises(mod.OptPOutStableError):
                mod.assert_no_foreign_rsp_forward(
                    ghc_args, str(pkg), str(out), source_dirs, []
                )
        finally:
            os.chdir(ROOT)
            td.cleanup()


class LibffiNoOutOptpRspH2010Kv818Tests(unittest.TestCase):
    def test_kv818_sibling_topology_main_gate_passes(self) -> None:
        mod = _load(PROPOSED)
        td, out_root, src, build, macros = _kv818_sibling_tree()
        try:
            os.chmod(src, stat.S_IRUSR | stat.S_IXUSR)
            mods = _module_names()
            rsp = out_root / "mods.rsp"
            rsp.write_text(mod.escape_args(mods), encoding="utf-8")
            user = _h2010_head(macros, build) + ["@" + str(rsp)]
            created: list[str] = []
            ghc, source_dirs = _simulate_main_rsp_gate(
                mod, user, str(out_root), str(src), created
            )
            at = [a for a in ghc if a.startswith("@")][0]
            token = at[1:]
            self.assertTrue(
                os.path.isfile(os.path.normpath(os.path.join(str(src), token)))
            )
            self.assertIn("..", at)
            self.assertEqual(len(mod.created_rsp_paths(created)), 1)
            self.assertTrue(source_dirs)
        finally:
            os.chmod(src, 0o755)
            td.cleanup()

    def test_kv818_writable_cwd_no_dotdot(self) -> None:
        mod = _load(PROPOSED)
        td = tempfile.TemporaryDirectory(prefix="optp-rsp-h2010-child-")
        out_root = Path(td.name) / "out"
        pkg = out_root / "pkg"
        build = pkg / "build"
        pkg.mkdir(parents=True)
        build.mkdir()
        macros = build / "m.h"
        macros.write_bytes(b"x\n")
        rsp = pkg / "m.rsp"
        rsp.write_text(mod.escape_args(["Prelude"]), encoding="utf-8")
        user = _h2010_head(macros, build) + ["@" + str(rsp)]
        created: list[str] = []
        ghc, _ = _simulate_main_rsp_gate(
            mod, user, str(out_root), str(pkg), created
        )
        at = [a for a in ghc if a.startswith("@")][0]
        self.assertTrue(at.startswith("@" + SHADOW + "/"))
        self.assertNotIn("..", at)
        td.cleanup()


class LibffiNoOutOptpRspProposalMetaTests(unittest.TestCase):
    def test_root_cause_documents_dispatch(self) -> None:
        rc = (EV / "root-cause.md").read_text(encoding="utf-8")
        self.assertIn("dest_not_under_approved_shadow", rc)
        self.assertIn("cwd_local_rsp_relative_optp", rc)


class LibffiNoOutOptpRspReviewMetaTests(unittest.TestCase):
    def test_review_may_semantic_wire(self) -> None:
        report = json.loads((REVIEW / "report.json").read_text(encoding="utf-8"))
        self.assertTrue(report["verdict"]["semantic_wire_may_proceed"])

    def test_addendum_resolves_f102_findings(self) -> None:
        add = json.loads((ADDENDUM / "report.json").read_text(encoding="utf-8"))
        self.assertTrue(add["verdict"]["semantic_wire_may_proceed"])
        resolved = {f["id"]: f["resolution"] for f in add["finding_addendum"]}
        self.assertEqual(resolved["F102-M1"], "resolved")
        self.assertEqual(resolved["F102-M2"], "resolved")
        self.assertEqual(resolved["F102-L1"], "resolved")
        self.assertEqual(resolved["F102-L2"], "retained")
        self.assertEqual(resolved["F102-L3"], "retained")


if __name__ == "__main__":
    unittest.main()
